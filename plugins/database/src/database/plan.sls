#!tuna
(plugin (database plan))
(import (buffers) (document) (editing) (views) (layout) (commands) (keys) (modes) (mode-icons) (hooks) (options) (tables) (undo) (files) (kill-ring) (ask) (icons) (haml)
        (database shown) (database rows) (database driver) (database statement) (database plans) (database facts) (database session)
        (database connecting) (database look) (database editor) (database runs) (database results) (database asking) (database running))

(define %self (current-owner))

(tables:define-table keymap "Keys in the plan of a statement.")
(tables:define-table fold-keymap "Clicks on the mark before a step of a plan.")
(hooks:define-hook mode-hook "Called in the buffer of a plan when its mode is set.")
(modes:define-major-mode mode (parent modes:special) (lighter "Plan") (keymap keymap) (hook mode-hook) (plugin-only #t))

;; statement is what the plan is of. plan is
;; what was read, lines the database's own words, and measured? whether the
;; statement was run for it; seconds and rows are what that took and gave.
;; stage is reading, ready, failed with a condition in problem, or stopped.
;; folded are the places of steps whose own steps are hidden, a list of
;; numbers from the top down. subject is what it was asked of,
;; waiting? whether the user is asked if the statement may be run, and task
;; the one that reads it, or #f.
(define-record-type (%plan %make-plan plan-page?)
  (sealed #t)
  (fields buffer editor (mutable subject) (mutable statement) (mutable plan) (mutable lines) (mutable measured?) (mutable seconds) (mutable rows)
          (mutable stage) (mutable since) (mutable problem) (mutable folded) (mutable text?) (mutable waiting?) (mutable task)))

(define %all (make-ephemeron-eq-hashtable))
(define (of b) (and b (eq-hashtable-ref %all b #f)))
(define (in view) (and view (of (views:buffer view))))
(define (editor p) (%plan-editor p))
(define (subject p) (%plan-subject p))
(define (left-behind? p) (not (equal? (subject p) (database/editor:editor-subject (editor p)))))
(define (measured? p) (%plan-measured? p))
(define (text? p) (%plan-text? p))
(define (ready? p) (eq? 'ready (%plan-stage p)))
(define (%here who) (or (in (views:current)) (error who "Not in a plan")))

;;; What it is made of

(define (%draw-page node view) (haml (:div.database-page.database-plan (views:draw-children view node))))
(define (%draw-code node view) (haml (:div.database-code (views:draw-children view node))))

(define (%draw-fold node view)
  (case (document:node-attribute node 'state)
    [(open) (haml (:button.database-step-chevron ([type "button"] [tabindex "-1"] [title "Hide the steps under it  TAB"] [data-tuna-at (views:keymap-mark fold-keymap)]) (icons:icon 'chevron-down "▾")))]
    [(closed) (haml (:button.database-step-chevron ([type "button"] [tabindex "-1"] [title "Show the steps under it  TAB"] [data-tuna-at (views:keymap-mark fold-keymap)]) (icons:icon 'chevron-right "▸")))]
    [else (haml (:span.database-step-chevron))]))

(define (%draw-share node view) (haml (:i.database-share ([style "--database-share:" (document:node-attribute node 'share)]))))

(define (%draw-note node view)
  (let* ([p (in view)] [s (and p (%step-at p view))] [text (if s (%note s) "")])
    (haml (:p.database-muted (if (string=? text "") (or (document:node-attribute node 'text #f) "") text)))))

(define (%draw-state node view)
  (let ([p (in view)])
    (case (and p (%plan-stage p))
      [(failed) (apply database/look:notice (database/look:failure-text (%plan-problem p)) 'failed (map database/look:paragraph (database/look:failure-lines (%plan-problem p))))]
      [(stopped) (database/look:notice "Stopped." #f)]
      [(reading)
       (if (database/look:waiting-long? (%plan-since p))
           (database/look:notice (format "~a, ~a s" (if (database/runs:running (%plan-editor p)) "Waiting for the statement that runs" (if (measured? p) "Running it" "Asking for the plan")) (exact (floor (database/look:seconds-since (%plan-since p))))) #f
             (database/look:buttons (database/look:button stop "Stop" "C-c C-k" "Stop  C-c C-k")))
           '())]
      [else '()])))

(buffers:define-kind %page (content nodes) (draw %draw-page))
(buffers:define-kind %code (draw %draw-code))
(buffers:define-kind %fold (content atom) (inline) (stops none) (draw %draw-fold))
(buffers:define-kind %share (content atom) (inline) (stops none) (draw %draw-share))
(buffers:define-kind %note-line (content atom) (stops none) (draw %draw-note))
(buffers:define-kind %state (content atom) (stops none) (draw %draw-state))

(define (%milliseconds n)
  (cond [(= n 0) "0 ms"] [(< n 0.1) "<0.1 ms"] [(< n 1000) (let ([s (format "~,1f" (inexact n))]) (string-append s " ms"))] [else (format "~,2f s" (inexact (/ n 1000)))]))

(define (%figure n) (if (integer? n) (grouped (exact n)) (format "~,1f" (inexact n))))

(define (%every steps) (apply append (map (lambda (s) (cons s (%every (step-children s)))) steps)))

;; An estimate is wrong where it is off by ten, among rows enough to
;; matter.
(define (%off s)
  (let ([rows (step-rows s)] [guess (step-estimate s)])
    (if (and rows guess (not (step-never-run? s)) (>= (max rows guess) 100))
        (let ([times (/ (max rows guess 1) (max 1 (min rows guess)))]) (if (>= times 10) (format "~a × too ~a" (grouped (exact (round times))) (if (> rows guess) "few" "many")) ""))
        "")))

(define (%steps-table p)
  (let* ([steps (plan-steps (%plan-plan p))] [every (%every steps)] [times? (exists step-time every)] [costs? (and (not times?) (exists step-cost every))] [rows? (and (not times?) (not costs?) (exists step-rows every))]
         [own (lambda (s) (or (if times? (step-time s) (step-cost s)) 0))] [total (fold-left + 0 (map own every))] [slowest (and times? (pair? every) (fold-left (lambda (best s) (if (> (own s) (own best)) s best)) (car every) (cdr every)))]
         [loops? (and times? (exists (lambda (s) (and (step-loops s) (> (step-loops s) 1))) every))] [off? (and times? (exists (lambda (s) (not (string=? "" (%off s)))) every))])
    (define (labelled name text . class) (database/facts:cell (append (list (cons 'align "end") (cons 'label name)) (if (null? class) '() (list (cons 'class (car class))))) text))
    (define (share s) (%share (list (cons 'share (if (> total 0) (format "~,4f" (inexact (/ (own s) total))) "0")))))
    (define (cells s place depth)
      (cons
        (database/facts:cell (list (cons 'class "database-step") (cons 'depth depth))
          (%fold (list (cons 'state (cond [(null? (step-children s)) #f] [(member place (%plan-folded p)) 'closed] [else 'open]))))
          (string-append (if (step-label s) (string-append (step-label s) ": ") "") (step-name s))
          (if (string=? "" (step-about s)) "" " ") (database/facts:cell '((class . "database-muted")) (one-line (step-about s))))
        (cond
          [times?
           (append
             (list (labelled "Own time" (if (step-never-run? s) "never run" (%milliseconds (own s))) "database-slow") (database/facts:cell '() (share s))
                   (labelled "Rows" (if (step-rows s) (%figure (step-rows s)) "")) (labelled "Estimated" (if (step-estimate s) (%figure (step-estimate s)) "")))
             (if loops? (list (if (and (step-loops s) (> (step-loops s) 1)) (labelled "Loops" (%figure (step-loops s))) (database/facts:plain ""))) '())
             (if off? (list (database/facts:cell '((class . "database-off")) (%off s))) '()))]
          [costs? (list (labelled "Own cost" (%figure (round (own s)))) (database/facts:cell '() (share s)) (labelled "Rows, estimated" (if (step-estimate s) (%figure (step-estimate s)) "")))]
          [else (list (database/facts:plain ""))])))
    (define (rows steps above)
      (apply append
        (map (lambda (s i)
               (let ([place (append above (list i))])
                 (cons (database/facts:row-with (if (and slowest (eq? s slowest) (> (own s) (/ total 4))) '((slow . #t)) '()) place (cells s place (length above)))
                   (if (member place (%plan-folded p)) '() (rows (step-children s) place)))))
             steps (iota (length steps)))))
    (define heading
      (cond
        [times? (append '("Step" ("Own time") "" ("Rows") ("Estimated")) (if loops? '(("Loops")) '()) (if off? '("") '()))]
        [costs? '("Step" ("Own cost") "" ("Rows, estimated"))]
        [else #f]))
    (define tracks
      (cond [times? (string-append "minmax(0, max-content) max-content 6rem max-content max-content" (if loops? " max-content" "") (if off? " max-content" ""))] [costs? "minmax(0, max-content) max-content 6rem max-content"] [else "minmax(0, max-content) max-content"]))
    (apply database/facts:facts (list (cons 'tracks tracks) (cons 'key 'steps)) (append (if heading (list (apply database/facts:head heading)) '()) (rows steps '())))))

(define (%step-at p view)
  (let* ([doc (buffers:document (%plan-buffer p))] [point (views:point view)]
         ;; A line's start is before the row that begins there.
         [at (fxmin (document:length doc) (fxmax point (fx+ 2 (document:line-start doc (document:line doc point)))))])
    (let walk ([node (document:token doc 0)])
      (let ([found #f])
        (document:for-each-child node at (fx+ at 1)
          (lambda (child start) (when (and (not found) (document:node? child) (fx<= (document:node-start child) at) (fx< at (document:node-end child))) (set! found child))))
        (cond
          [(not found) #f]
          [(let ([key (document:node-attribute found 'key #f)]) (and (pair? key) key)) => (lambda (place) (%step p place))]
          [else (if (document:atom? found) #f (walk found))])))))

(define (%step p place)
  (let loop ([steps (plan-steps (%plan-plan p))] [place place])
    (and (fx< (car place) (length steps)) (let ([s (list-ref steps (car place))]) (if (null? (cdr place)) s (loop (step-children s) (cdr place)))))))

(define (%place-at p view)
  (let ([s (%step-at p view)])
    (and s (let search ([steps (plan-steps (%plan-plan p))] [above '()])
             (let loop ([steps steps] [i 0])
               (cond [(null? steps) #f] [(eq? s (car steps)) (append above (list i))] [(search (step-children (car steps)) (append above (list i)))] [else (loop (cdr steps) (fx+ i 1))]))))))

(define (%note s)
  (define (number name) (let ([v (step-property s name)]) (and v (string->number v))))
  (define (blocks word)
    (let* ([v (or (step-property s "Buffers") "")] [n (string-length v)] [m (string-length word)])
      (let loop ([i 0])
        (cond [(fx> (fx+ i m) n) 0]
              [(string=? word (substring v i (fx+ i m))) (let digits ([j (fx+ i m)]) (if (and (fx< j n) (char-numeric? (string-ref v j))) (digits (fx+ j 1)) (or (string->number (substring v (fx+ i m) j)) 0)))]
              [else (loop (fx+ i 1))]))))
  (let* ([loops (if (and (step-loops s) (> (step-loops s) 1)) (step-loops s) #f)] [removed (number "Rows Removed by Filter")] [hit (blocks "shared hit=")] [read (blocks "read=")] [rows (step-rows s)] [method (step-property s "Sort Method")]
         [parts (filter values
                  (list (and removed rows (string-append (format "read ~a rows and kept ~a" (%figure (+ removed rows)) (%figure rows)) (if loops (format " in each of ~a loops" (%figure loops)) "")))
                        (and (> (+ hit read) 0) (string-append (plural (+ hit read) "block") (if (> read 0) (format ", ~a of them from disk" (grouped read)) ", none from disk")))
                        (and method (string-append "sorted by " method))
                        (and (step-property s "Workers Launched") (format "~a workers" (step-property s "Workers Launched")))))])
    (if (null? parts) "" (string-append "At point: " (fold-left (lambda (all part) (string-append all ". " (string (char-upcase (string-ref part 0))) (substring part 1 (string-length part)))) (car parts) (cdr parts)) "."))))

(define (%lines-text lines) (apply string-append (map (lambda (line) (string-append line "\n")) lines)))

(define (%datums p)
  (cond
    [(not (ready? p)) (list (%state '((key . state))))]
    [(text? p) (list (%code '((key . text)) (%lines-text (%plan-lines p))))]
    [else
     (list (%steps-table p)
       (%note-line (list (cons 'key 'note)
                     (cons 'text (cond [(measured? p) (if (eq? 'sqlite (database/editor:kind (%plan-editor p))) "SQLite measures the whole statement, not its steps." "")]
                                       [(eq? 'sqlite (database/editor:kind (%plan-editor p))) "SQLite says what it will do, and no cost."]
                                       [else "A cost is the planner’s own unit, not a time."])))))]))

(define (%write! p)
  (when (buffers:live? (%plan-buffer p))
    (buffers:with-buffer (%plan-buffer p) (options:set-local! views:cursor-visible (and (ready? p) (text? p))))
    (buffers:reconcile! (%plan-buffer p) (document:token (buffers:document (%plan-buffer p)) 0) (%datums p))))

;;; Asking for it

(define (%text v) (if (string? v) v (format "~a" v)))

;; The plan, its lines, and for one that was measured how many rows the
;; statement gave and in what time. run runs the parts, such as
;; link-run-and-undo.
(define (%read-plan statement measure? run postgres?)
  (define sql (database/runs:statement-sent statement))
  (define sent-with (database/runs:statement-values statement))
  (lambda (link tell)
    (define (rows-of run text)
      (let ([found '()])
        (run link (numbered-text text sent-with) (lambda (rows) (do ([i 0 (fx+ i 1)]) ((fx= i (rows-count rows))) (set! found (cons (rows-row rows i) found))) #t))
        (reverse found)))
    (if postgres?
        (let ([lines (map (lambda (row) (vector-ref row 0)) (rows-of run (string-append (if measure? "explain (analyze, buffers) " "explain ") sql)))])
          (values (read-postgres-plan lines) lines #f #f))
        (let* ([steps (map (lambda (row) (list (vector-ref row 0) (vector-ref row 1) (%text (vector-ref row 3)))) (rows-of link-run-and-undo (string-append "explain query plan " sql)))]
               [start (current-time 'time-monotonic)] [n 0])
          (when measure? (run link (numbered-text sql sent-with) (lambda (rows) (set! n (fx+ n (rows-count rows))) #t)))
          (values (read-sqlite-plan steps) (%indented steps) n (and measure? (database/runs:seconds-from start)))))))

(define (%indented steps)
  (let under ([parent 0] [depth 0])
    (apply append (map (lambda (s) (cons (string-append (make-string (fx* 2 depth) #\space) (caddr s)) (under (car s) (fx+ depth 1)))) (filter (lambda (s) (eqv? parent (cadr s))) steps)))))

(define (%read! p measure? era)
  (let* ([e (%plan-editor p)])
    (when (left-behind? p)
      (error 'database/plan (format "This is of ~a, and ~a runs on ~a by now. C-c C-p in it asks there" (database/connecting:subject-text (subject p)) (buffers:name (database/editor:editor-buffer e)) (database/editor:name e))))
    (cond [(database/editor:why-not e era) => (lambda (text) (error 'database/plan text))])
    (let ([had (and (ready? p) (list (measured? p)))])
      (define (reading! measured?)
        (%plan-stage-set! p 'reading)
        (%plan-since-set! p (current-time 'time-utc))
        (%plan-measured?-set! p measured?)
        (database/look:tick-while! (lambda () (eq? 'reading (%plan-stage p))))
        (%write! p))
      (define (ask-for run)
        (let-values ([(plan lines rows seconds)
                      (database/connecting:raising-loss
                        (lambda () (database/session:call (database/editor:session! e era) #f (%read-plan (%plan-statement p) measure? run (eq? 'postgres (database/editor:kind e))) (database/editor:link e))))])
          (%plan-plan-set! p plan)
          (%plan-lines-set! p lines)
          (%plan-rows-set! p rows)
          (%plan-seconds-set! p seconds)
          (%plan-folded-set! p '())
          (%plan-stage-set! p 'ready)
          (%write! p)
          (%to-first-step! p)))
      ;; What was read before stands while the user is asked, and after
      ;; a no.
      (define (agreed?)
        (when had
          (%plan-stage-set! p 'ready)
          (%plan-measured?-set! p (car had)))
        (%plan-waiting?-set! p #t)
        (%write! p)
        (let ([yes? (guard (c [#t (%plan-waiting?-set! p #f) (raise c)]) (database/editor:call-asking e (lambda () (%agrees? p))))])
          (%plan-waiting?-set! p #f)
          (%write! p)
          yes?))
      (%plan-task-set! p (current-task))
      (guard (c [#t (let ([c (if (cancelled? c) (cancelled-reason c) c)])
                      (unless (and had (ready? p))
                        (%plan-problem-set! p c)
                        (%plan-stage-set! p (if (condition? c) 'failed 'stopped))
                        (%write! p)))])
        (reading! measure?)
        (when (eq? 'failed (database/editor:transaction e)) (error 'database "The transaction has failed, and the server takes nothing more in it. Roll it back first"))
        (if (not measure?)
            (ask-for link-run-and-undo)
            (let ([writes (guard (c [(and (failure? c) (eq? 'read-only (failure-kind c))) c]) (ask-for link-run-read-only) #f)])
              (when writes
                (when (database/editor:read-only? e) (raise writes))
                (cond
                  [(not (eq? (views:buffer (layout:selected-view)) (%plan-buffer p))) (error 'database "It writes, and by the time that was known you were elsewhere. Ask again to be asked")]
                  [(agreed?) (reading! #t) (ask-for link-run-and-undo)]
                  [had (void)]
                  [else (%read! p #f era)]))))))))

(define (%agrees? p)
  (ask:yes-or-no?
    (format "Measuring runs “~a”, which writes to ~a, and then undoes it. Numbers taken from sequences stay taken. Run it? "
      (database/runs:statement-text (%plan-statement p)) (database/connecting:subject-text (subject p)))))

(define (%to-first-step! p)
  (for-each (lambda (v) (views:set-point! v (let ([doc (buffers:document (%plan-buffer p))]) (if (text? p) 1 (%line-of-slowest p doc))))) (views:showing (%plan-buffer p))))

;; The slow step is what one measures for.
(define (%line-of-slowest p doc)
  (let ([found #f] [first #f])
    (let walk ([node (document:token doc 0)])
      (document:for-each-child node 0 (document:length doc)
        (lambda (child at)
          (when (and (document:node? child) (not (document:atom? child)))
            (cond
              [(pair? (document:node-attribute child 'key #f)) (unless first (set! first (fx+ (document:node-start child) 1))) (when (and (not found) (document:node-attribute child 'slow #f)) (set! found (fx+ (document:node-start child) 1)))]
              [else (walk child)])))))
    (or found first 0)))

(define (%buffer-for e)
  (or (find (lambda (b) (let ([p (of b)]) (and p (eq? e (%plan-editor p))))) (buffers:all))
      (call-as-owner %self
        (lambda ()
          (let ([b (buffers:make (buffers:free-name (format "*plan: ~a*" (database/results:editor-name e))) (%page '()))])
            (buffers:set-silent! b #t)
            (eq-hashtable-set! %all b (%make-plan b e (database/editor:editor-subject e) #f #f '() #f #f #f 'reading (current-time 'time-utc) #f '() #f #f #f))
            (modes:set-major-mode mode b)
            (buffers:with-buffer b (options:set-local! files:offer-save? #f undo:limit 0 views:cursor-visible #f))
            (buffers:set-read-only! b #t)
            b)))))

;; What a database plans, which nothing about a transaction is among: to
;; measure a COMMIT would commit.
(define (%has-plan? statement)
  (let ([verb (database/runs:statement-verb statement)])
    (or (and (member verb '("select" "insert" "update" "delete" "merge" "replace" "execute" "declare")) #t)
        (and (string=? verb "create") (database/runs:makes-table-of-query? statement)))))

(commands:define-command (show)
  "Shows the plan of the statement at point or of the region, which is not run."
  (let*-values ([(b) (values (buffers:current))] [(view) (values (views:current))])
    (database/editor:need-sql! 'database/plan:show b)
    (let* ([e (or (database/editor:need! b) (error 'database/plan:show "No connection was chosen"))] [range (or (database/running:meant view) (error 'database/plan:show "No statement is here"))]
           [statements (database/running:statements 'database/plan:show b (car range) (cdr range))])
      (unless (and (pair? statements) (null? (cdr statements))) (error 'database/plan:show (if (null? statements) "No statement is here" "A plan is of one statement")))
      (let ([verb (database/runs:statement-verb (car statements))] [era (database/editor:era e)])
        (unless (%has-plan? (car statements))
          (error 'database/plan:show (if (string=? verb "explain") "This is an EXPLAIN already. C-c C-c runs it" (string-append (string-upcase verb) " has no plan"))))
        (cond [(database/editor:why-not e era) => (lambda (text) (error 'database/plan:show text))])
        (let* ([statement (car (database/asking:with-values e statements era))] [pb (%buffer-for e)] [p (of pb)])
          (cond [(database/runs:statement-problem statement) => raise])
          (%plan-subject-set! p (database/editor:editor-subject e))
          (%plan-stage-set! p 'reading)
          (%plan-statement-set! p statement)
          (%plan-text?-set! p #f)
          (layout:select! (database/results:show-beside! e pb))
          (%read! p #f era))))))

(commands:define-command (measure) "Runs the statement to measure each step, asking first where it writes, and undoes what it did." (%read-here! 'database/plan:measure #t))
(commands:define-command (estimate) "Shows the plan as it is estimated, without running the statement." (%read-here! 'database/plan:estimate #f))

(define (%read-here! who measure?) (let ([p (%here who)]) (%read! p measure? (database/editor:era (editor p)))))

(commands:define-command (toggle-text)
  "Shows the plan in the database's own words, or as steps again."
  (let ([p (%here 'database/plan:toggle-text)])
    (unless (ready? p) (error 'database/plan:toggle-text "The plan is not here yet"))
    (%plan-text?-set! p (not (text? p)))
    (%write! p)
    (%to-first-step! p)))

(commands:define-command (copy)
  "Copies the region, or with none the plan in the database's own words."
  (let ([p (%here 'database/plan:copy)])
    (if (pair? (views:region-bounds (views:current)))
        (commands:run editing:kill-ring-save)
        (begin
          (unless (ready? p) (error 'database/plan:copy "The plan is not here yet"))
          (kill-ring:push! (list (%lines-text (%plan-lines p))))
          (ask:message "Copied the plan as text")))))

(commands:define-command (stop) "Stops asking for the plan, or measuring it."
  (let ([p (%here 'database/plan:stop)])
    (unless (eq? 'reading (%plan-stage p)) (error 'database/plan:stop "Nothing is asked for"))
    (cancel-task (%plan-task p) 'stopped)))

(commands:define-command (toggle-step)
  "Hides the steps under the one at point, or shows them again."
  (let* ([p (%here 'database/plan:toggle-step)] [view (views:current)] [place (and (ready? p) (not (text? p)) (%place-at p view))])
    (unless (and place (pair? (step-children (%step p place)))) (error 'database/plan:toggle-step "No step is under this one"))
    (%plan-folded-set! p (if (member place (%plan-folded p)) (remove place (%plan-folded p)) (cons place (%plan-folded p))))
    (%write! p)))

(commands:define-command (toggle-clicked [event (keys:command-event)])
  "Hides or shows the steps under the one whose mark was clicked."
  (views:with-view (database/look:turn-to! (keys:event-start event)) (toggle-step)))

(define (words p)
  (string-append (cond [(not (measured? p)) "Estimated, not run"] [(eq? 'reading (%plan-stage p)) "Measuring"] [else "Measured by running it"])
    (if (%plan-waiting? p) "; waits for your answer" "")))

(define (about-text p)
  (if (not (ready? p))
      ""
      (let* ([plan (%plan-plan p)] [steps (plan-steps plan)] [execution (plan-execution plan)])
        (cond
          [execution (string-append (%milliseconds execution) (if (plan-planning plan) (format ", and ~a to plan" (%milliseconds (plan-planning plan))) ""))]
          [(%plan-seconds p) => (lambda (seconds) (format "~a, ~a" (%milliseconds (* 1000 seconds)) (plural (%plan-rows p) "row")))]
          [(and (pair? steps) (exists step-cost (%every steps))) (string-append "cost " (%figure (round (fold-left + 0 (filter values (map step-cost (%every steps)))))))]
          [else ""]))))

(define (%editor-of view) (let ([p (in view)]) (and p (%plan-editor p))))

(hooks:add! database/results:editors %editor-of)
(hooks:add! database/connecting:subjects (lambda (view) (let ([p (in view)]) (and p (subject p)))))
(hooks:add! database/editor:killed (lambda (e) (for-each (lambda (b) (let ([p (of b)]) (when (and p (eq? e (%plan-editor p))) (buffers:kill! b)))) (buffers:all))))
(tables:set! mode-icons:icons mode '(interface list-tree))
(keys:bind! fold-keymap "<mouse-1>" toggle-clicked)
(database/look:ignore-presses! fold-keymap)
