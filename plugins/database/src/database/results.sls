#!tuna
(plugin (database results))
(import (buffers) (views) (layout) (layout-split) (commands) (keys) (modes) (mode-icons) (hooks) (options) (tables) (ending) (next-error) (kill-ring) (pulse) (ask) (icons) (haml)
        (database shown) (database driver) (database transaction) (database statement) (database catalogue) (database table) (database grid) (database look) (database going) (database connecting) (database editor) (database runs))

(define %self (current-owner))

(tables:define-table keymap "Keys in the results of SQL.")
(tables:define-table entry-keymap "Clicks on the name of a statement over its results.")
(hooks:define-hook mode-hook "Called in a buffer of results when its mode is set.")
(modes:define-major-mode mode (parent modes:special) (lighter "Results") (keymap keymap) (hook mode-hook) (plugin-only #t))

;; What a run gave, in a buffer that shows one entry of it at a time.
;; chosen? tells that the user chose the entry himself, and kept? that the
;; next run is to open another buffer. grids holds the rows of each entry
;; as they were laid out.
(define-record-type (%results %make-results results?)
  (sealed #t)
  (fields buffer (mutable run) (mutable entry) (mutable chosen?) (mutable kept?) grids))

(define %all (make-ephemeron-eq-hashtable))
(define (of b) (and b (eq-hashtable-ref %all b #f)))
(define (in view) (and view (of (views:buffer view))))
(define (entry r) (%results-entry r))
(define (run r) (%results-run r))
(define (kept? r) (%results-kept? r))
(define (editor r) (database/runs:run-editor (run r)))

;; What the statement shown was sent to, which the buffer may have left
;; since.
(define (subject r) (let ([entry (%results-entry r)]) (if entry (database/runs:entry-subject entry) (database/editor:editor-subject (editor r)))))
(define (left-behind? r) (not (equal? (subject r) (database/editor:editor-subject (editor r)))))

(define (%every) (filter values (map of (buffers:all))))
(define (%here who) (or (in (views:current)) (error who "Not in the results of SQL")))

(define (entry-editor entry) (database/runs:entry-editor entry))

(define (editor-name e)
  (let* ([name (buffers:name (database/editor:editor-buffer e))] [n (string-length name)])
    (if (and (fx> n 2) (char=? #\* (string-ref name 0)) (char=? #\* (string-ref name (fx- n 1)))) (substring name 1 (fx- n 1)) name)))

;;; The buffer

(define (%make-for r)
  (call-as-owner %self
    (lambda ()
      (let* ([b (database/grid:make-result-buffer (buffers:free-name (format "*results: ~a*" (editor-name (database/runs:run-editor r)))) mode)] [results (%make-results b r #f #f #f (make-weak-eq-hashtable))])
        (buffers:set-silent! b #t)
        (eq-hashtable-set! %all b results)
        (buffers:with-buffer b (options:set-local! next-error:function %next-error views:position-description %describe-position))
        results))))

(define (%describe-position view)
  (let* ([results (in view)] [g (database/grid:in view)] [entry (and results (%results-entry results))])
    (cond
      [(and g (database/grid:some-row? g)) (views:describe-at-point view)]
      [(not entry) #f]
      [(%loss-of entry) "Not connected"]
      [else
       (case (database/runs:entry-state entry)
         [(running) (if (database/runs:entry-stopping entry) "Stopping" "Running")]
         [(waiting asking) "Waiting"]
         [(failed) "1 error"]
         [(stopped) "Stopped"]
         [(lost) "Not connected"]
         [(skipped) "Not run"]
         [else (cond [(database/editor:transaction (entry-editor entry)) "In transaction"] [(database/runs:entry-changed entry) => (lambda (n) (plural n "row"))] [else "Done"])])])))

(define (%current e) (find (lambda (r) (and (eq? e (editor r)) (not (kept? r)))) (%every)))

(define (%results-for r)
  (let ([found (or (find (lambda (results) (eq? r (run results))) (%every)) (%current (database/runs:run-editor r)))])
    (cond
      [(not found) (%make-for r)]
      [(eq? r (run found)) found]
      [else
       (%results-run-set! found r)
       (%results-entry-set! found #f)
       (%results-chosen?-set! found #f)
       found])))

;; An entry with no rows is shown as rows that have no columns, whose foot
;; says what there is to say.
(define (%grid-of results entry)
  (let ([t (database/runs:entry-table entry)] [known (eq-hashtable-ref (%results-grids results) entry #f)])
    (if (and known (or (not t) (eq? t (database/grid:grid-table known))))
        known
        (let ([g (database/grid:make-result (%results-buffer results) (or t (%no-rows (entry-editor entry))))])
          (eq-hashtable-set! (%results-grids results) entry g)
          g))))

(define (%no-rows e)
  (let ([subject (database/editor:editor-subject e)])
    (database/table:make-result (car subject) (cdr subject) #f (make-relation #f "" 'result #f #f (vector) #f #f #f '() #f #f))))

(define (%show-entry! results entry)
  (let* ([b (%results-buffer results)] [old (%results-entry results)] [shown (database/grid:of b)] [g (%grid-of results entry)] [views (views:showing b)])
    (unless (eq? g shown)
      (when (and old shown (pair? views) (database/grid:some-row? shown))
        (let-values ([(i k) (database/grid:point-cell shown (car views))]) (database/runs:set-entry-place! old (cons i k))))
      (%results-entry-set! results entry)
      (database/grid:show-result! g (database/runs:entry-place entry)))
    (%results-entry-set! results entry)))

(define (%choice results)
  (let* ([entries (let ([newest (remp (lambda (entry) (eq? 'skipped (database/runs:entry-state entry))) (database/runs:newest-entries (run results)))]) (if (null? newest) (database/runs:run-entries (run results)) newest))] [with (lambda (state) (find (lambda (entry) (eq? state (database/runs:entry-state entry))) entries))] [last-first (reverse entries)])
    (or (with 'running) (with 'asking)
        (find (lambda (entry) (memq (database/runs:entry-state entry) '(failed lost stopped))) last-first)
        (find (lambda (entry) (and (database/runs:entry-table entry) (eq? 'done (database/runs:entry-state entry)))) last-first)
        (find (lambda (entry) (not (memq (database/runs:entry-state entry) '(waiting skipped)))) last-first)
        (car entries))))

(define (%update! results)
  (let ([entry (if (and (%results-chosen? results) (%results-entry results)) (%results-entry results) (%choice results))])
    (%show-entry! results entry)))

(define (%follow-run! r what)
  (when (buffers:live? (database/editor:editor-buffer (database/runs:run-editor r)))
    (let ([results (%results-for r)])
      (when (and (pair? what) (eq? 'added (car what))) (%results-chosen?-set! results #f))
      (%update! results)
      (when (and (pair? what) (eq? 'ended (car what))) (%let-go! results)))))

;; All the rows kept come to no more than one result may have: those shown
;; first go first.
(define (%let-go! results)
  (let loop ([entries (reverse (database/runs:run-entries (run results)))] [size 0])
    (unless (null? entries)
      (let* ([entry (car entries)] [t (database/runs:entry-table entry)] [size (+ size (if t (database/table:size t) 0))])
        (when (and t (> size (database/runs:most-bytes)) (not (eq? entry (%results-entry results))))
          (eq-hashtable-delete! (%results-grids results) entry)
          (database/runs:let-rows-go! entry))
        (loop (cdr entries) size)))))

(define (show-beside! e b)
  (define (spare? v)
    (let ([other (%editor-in v)])
      (and other (not (eq? (views:buffer v) (database/editor:editor-buffer other)))
           (or (eq? e other) (not (layout:reuse-view (database/editor:editor-buffer other)))))))
  (or (layout:reuse-view b)
      (let ([v (find spare? (layout:views))]) (and v (begin (views:set-buffer! v b) v)))
      (views:with-view (or (layout:reuse-view (database/editor:editor-buffer e)) (views:current)) (layout:display-buffer b layout-split:display-below))))

(define (%editor-in view)
  (let ([results (in view)])
    (cond [results (and (not (kept? results)) (editor results))] [(database/editor:in view)] [else (exists (lambda (entry) (entry view)) (hooks:entries editors))])))

(define (show! e)
  (let* ([r (database/runs:latest e)] [results (and r (%results-for r))])
    (unless results (error 'database "Nothing was run here yet"))
    (show-beside! e (%results-buffer results))))

;;; What is said of an entry

(define (%rows-text entry)
  (string-append (if (database/runs:entry-more? entry) "first " "") (plural (let ([t (database/runs:entry-table entry)]) (if t (database/table:count t) 0)) "row")))

(define (%has-columns? entry) (let ([t (database/runs:entry-table entry)]) (and t (fx> (vector-length (relation-columns (database/table:relation t))) 0))))

(define (%seconds-text entry)
  (let ([s (or (database/runs:entry-seconds entry) 0)]) (if (< s 0.001) "<1 ms" (database/look:milliseconds-text s))))
(define (%running-text entry) (let ([s (database/look:seconds-since (database/runs:entry-since entry))]) (if (< s 60) (format "~a s" (exact (floor s))) (database/look:milliseconds-text s))))

(define (%standing-text entry)
  (case (database/runs:entry-standing entry)
    [(open) "not committed"] [(committed) "committed"] [(undone) "undone"] [(prepared) "prepared"] [(unsure unknown) "not known whether committed"] [else #f]))

(define (%joined . parts) (let ([parts (filter values parts)]) (if (null? parts) "" (fold-left (lambda (all part) (string-append all ", " part)) (car parts) (cdr parts)))))

(define (figures entry)
  (let* ([n (fx+ (length (database/runs:entry-notices entry)) (database/runs:entry-missed entry))] [notices (and (fx> n 0) (plural n "notice"))] [verb (database/runs:entry-verb entry)])
    (case (database/runs:entry-state entry)
      [(waiting) "waiting"]
      [(asking) "waits for your answer"]
      [(running) (if (database/runs:entry-stopping entry) "stopping" (if (database/look:waiting-long? (database/runs:entry-since entry)) (%joined (%running-text entry) notices) ""))]
      [(failed) (if (database/runs:entry-taken-back? entry) "failed, undone" "failed")]
      [(stopped) "stopped"]
      [(lost) "connection lost"]
      [(skipped) "not run"]
      [else
       (if (eq? 'undone (database/runs:entry-standing entry))
           "undone"
           (%joined
             (cond [(database/runs:entry-changed entry) => (lambda (n) (plural n "row"))] [(%has-columns? entry) (%rows-text entry)] [else #f])
             (%standing-text entry)
             (and (not (member verb '("begin" "start" "commit" "end" "rollback" "abort" "savepoint" "release"))) (%seconds-text entry))
             notices))])))

(define (%entry-icon entry)
  (case (database/runs:entry-state entry)
    [(waiting asking) (icons:icon 'watch "waiting")]
    [(running) (icons:icon 'loading "running")]
    [(failed) (icons:icon 'error "failed")]
    [(stopped skipped lost) (icons:icon 'circle-slash "did not run to its end")]
    [else (if (eq? 'undone (database/runs:entry-standing entry)) (icons:icon 'circle-slash "undone") (icons:icon 'check "done"))]))

(define %entries-before 3)
(define %most-entries 12)

(define (%number-of entry entries) (let loop ([entries entries] [i 0]) (if (or (null? entries) (eq? entry (car entries))) i (loop (cdr entries) (fx+ i 1)))))

(define (show-runs view)
  (let ([results (in view)])
    (and results (%results-entry results)
         (let* ([entries (database/runs:run-entries (run results))] [n (length entries)] [at (%number-of (%results-entry results) entries)]
                [from (if (fx<= n %most-entries) 0 (fxmax 0 (fx- at %entries-before)))] [to (fxmin n (fx+ from %most-entries))])
           (haml
             (:span.database-terms.database-runs ([role "tablist"])
               (when (fx> from 0) (:span.database-muted (plural from "earlier" "earlier")))
               (map (lambda (entry i)
                      (haml
                        (:button.database-run ([type "button"] [role "tab"] [tabindex "-1"] [aria-selected (if (eq? entry (%results-entry results)) "true" "false")] [data-state (symbol->string (database/runs:entry-state entry))]
                                               [title (string-append (database/runs:entry-sql entry) "\nNext, previous  M-n M-p")] [data-tuna-at (views:keymap-mark entry-keymap (number->string i))])
                          (%entry-icon entry) (:span (one-line (database/runs:entry-summary entry)))
                          (let ([text (figures entry)]) (when (not (string=? text "")) (:span.database-muted text))))))
                    (list-head (list-tail entries from) (fx- to from)) (map (lambda (i) (fx+ i from)) (iota (fx- to from))))
               (when (fx< to n) (:span.database-muted (plural (fx- n to) "more" "more")))))))))

(define (%level-text level) (string-downcase level))

(define (%notices-list entry)
  (define missed (database/runs:entry-missed entry))
  (define first (if (fx> missed 0) (fxdiv (length (database/runs:entry-notices entry)) 2) 0))
  (haml
    (:ul.database-notices
      (map (lambda (n i)
             (let ([level (cadr n)] [text (caddr n)] [detail (cadddr n)] [hint (list-ref n 4)])
               (haml (when (and (fx> missed 0) (fx= i first)) (:li (:span) (:span.database-muted (string-append (plural missed "notice") " left out")) (:span)))
                 (:li ([data-level (%level-text level)]) (:span (%level-text level))
                       (:span text (when detail "\n" detail) (when hint "\nHint: " hint))
                       (:span (database/look:clock-seconds (car n)))))))
           (database/runs:entry-notices entry) (iota (length (database/runs:entry-notices entry)))))))

(define (show-notices view)
  (let* ([results (in view)] [entry (and results (%results-entry results))])
    (and entry (%has-columns? entry) (pair? (database/runs:entry-notices entry)) (%notices-list entry))))

(define (about-text results)
  (string-append (editor-name (editor results)) ", " (database/look:clock-text (database/runs:run-at (run results)))))

;;; In place of rows, or under them

(define (%past verb)
  (cond [(assoc verb '(("insert" . "inserted") ("update" . "updated") ("delete" . "deleted") ("replace" . "written") ("merge" . "changed"))) => cdr] [else #f]))

(define (%said-of entry)
  (let* ([n (database/runs:entry-changed entry)] [verb (database/runs:entry-verb entry)] [standing (database/runs:entry-standing entry)] [o (database/runs:entry-outcome entry)] [e (entry-editor entry)] [past (%past verb)])
    (define summary (one-line (database/runs:entry-summary entry)))
    (define (heading after) (if n (string-append (plural n "row") " " (or past "changed") after) (string-append "“" summary "” is done" after)))
    (cond
      [(and o (outcome-undone? o))
       (values (heading ", and taken back") #f
         (list (format "~a is read-only here, so each statement runs in a transaction of its own that is rolled back. What ~a does to the session does not last." (database/editor:name e) (string-upcase verb))))]
      [(eq? 'undone standing) (values (heading ", and undone") #f (list (if (database/runs:entry-taken-back? entry) "It did not happen: it was undone alone, or with a savepoint before it." "It did not happen: the transaction it was in was rolled back.")))]
      [(eq? 'open standing) (values (heading ", not committed yet") #f (list (if n "Others do not see it, and the rows it changed are locked until you commit or roll back." "Others do not see it until you commit.")))]
      [(eq? 'committed standing) (values (heading ", and committed") #f '())]
      [(eq? 'prepared standing) (values (heading ", and prepared") #f (list "Others see it once COMMIT PREPARED is run."))]
      [(memq standing '(unsure unknown)) (values (heading ", in a transaction of which it is not known whether it was committed") #f '())]
      [(member verb '("commit" "end"))
       (if (and o (equal? "ROLLBACK" (outcome-tag o)))
           (values "Rolled back" 'failed (list "The transaction had failed, so the server undid it in place of committing it."))
           (values "Committed" #f (list (if (eq? 'asked-after (database/runs:entry-note entry)) "The connection was lost before the server answered, so it was asked again afterwards: what the transaction wrote is there." "What the transaction wrote is seen by others now."))))]
      [(member verb '("begin" "start")) (values "A transaction is open" #f (list "What you write is seen by others once you commit."))]
      [(member verb '("rollback" "abort")) (values (if (string=? summary verb) "Rolled back" (string-append "“" summary "” is done")) #f (list "What was written since did not happen."))]
      [(and n (= n 0)) (values "No row matched" #f (list "Nothing was changed."))]
      [else (values (string-append "Done after " (%seconds-text entry)) #f '())])))

(define (%place-line entry)
  (let ([line (database/runs:error-line entry)] [code (let ([f (database/runs:entry-failure entry)]) (and (failure? f) (string? (failure-code f)) (failure-code f)))])
    (string-append (if line (format "Line ~a, column ~a. " (car line) (cdr line)) "") (if code (format "SQLSTATE ~a. " code) ""))))

(define (%transaction-note entry)
  (let* ([e (entry-editor entry)] [state (and (%newest? entry) (not (%left-behind? entry)) (database/editor:transaction e))] [left (database/runs:entry-left? entry)]
         [what (case left [(some) "What it had written before it failed stays."] [(maybe) "What it had committed itself before that stays."] [else #f])])
    (case state
      [(failed) "The server takes nothing more in this transaction."]
      [(open) (string-append (if what (string-append what " ") "") "The transaction is open still, and what was done before in it stands.")]
      [else (or what "Nothing was changed.")])))

(define (%left-behind? entry) (not (equal? (database/runs:entry-subject entry) (database/editor:editor-subject (entry-editor entry)))))

(define (%entries-beside entry) (database/runs:run-entries (database/runs:entry-run entry)))
(define (%undone? entry) (eq? 'undone (database/runs:entry-standing entry)))

(define (%loss-of entry) (and (%newest? entry) (not (%left-behind? entry)) (database/editor:loss (entry-editor entry))))

(define (%newest? entry) (eq? entry (find (lambda (other) (not (memq (database/runs:entry-state other) '(waiting asking skipped)))) (reverse (%entries-beside entry)))))

(define (transaction-buttons e)
  (list
    (if (eq? 'open (database/editor:transaction e)) (database/look:button commit "Commit" "C-c C-t c" "Commit  C-c C-t c") '())
    (database/look:button roll-back "Roll back" "C-c C-t k" "Roll back  C-c C-t k")))

(define (%failed-notice entry)
  (let* ([f (database/runs:entry-failure entry)] [e (entry-editor entry)] [failed? (and (%newest? entry) (eq? 'failed (database/editor:transaction e)))]
         [context (and (failure? f) (failure-context f))] [wrong-value (database/runs:entry-wrong-value entry)] [inside? (and context (not wrong-value) (not (failure-offset f)))]
         [undone? (database/runs:entry-taken-back? entry)])
    (apply database/look:notice (or wrong-value (database/look:failure-text f)) 'failed
      (append
        (if (failure? f) (map database/look:paragraph (filter values (list (and wrong-value (database/look:failure-text f)) (failure-detail f) (failure-hint f)))) '())
        (if inside? (list (database/look:paragraph (if (string=? "do" (database/runs:entry-verb entry)) "The line is counted from the start of the block: " "It happened inside a function that the statement calls, so no place in this text is wrong: ")) (haml (:p.database-code context))) '())
        (if (and (failure? f) (eq? 'read-only (failure-kind f)) (database/editor:read-only? e))
            (list (database/look:paragraph (format "~a is read-only here, so nothing was changed. C-c ? @ w lets it be written to." (database/editor:name e))))
            (list (database/look:paragraph (string-append (%place-line entry) (if undone? "It was undone, and the transaction goes on." (%transaction-note entry))))))
        (if failed? (list (database/look:paragraph (if (database/editor:undoable? e) "Undo this statement and go on from before it, or roll back all of it." "Roll it back to go on."))) '())
        (list
          (apply database/look:buttons
            (append
              (if (and (database/runs:error-line entry) (buffers:live? (database/editor:editor-buffer e))) (list (database/look:button go-to-error "Go to it" "M-g n" "Go to it  M-g n")) '())
              (if (and failed? (database/editor:undoable? e)) (list (database/look:button undo-statement "Undo this statement only" "C-c C-t z" "Undo this statement only  C-c C-t z")) '())
              (if failed? (list (database/look:button roll-back "Roll back all" "C-c C-t k" "Roll back all  C-c C-t k")) '())
              (if (and (failure? f) (memq (failure-kind f) '(password pooled))) (list (database/look:button choose-connection "Choose the connection" "C-c C-i" "Choose the connection  C-c C-i")) '()))))))))

(define (%beside-in-transaction entry)
  (let ([t (database/runs:entry-transaction entry)])
    (if t (filter (lambda (other) (eq? t (database/runs:entry-transaction other))) (%entries-beside entry)) '())))

(define (%stopped-notice entry)
  (let* ([e (entry-editor entry)] [f (database/runs:entry-failure entry)] [undone? (and (not (exists (lambda (other) (eq? 'open (database/runs:entry-standing other))) (%beside-in-transaction entry))) (exists %undone? (%beside-in-transaction entry)))]
         [state (and (%newest? entry) (not (%left-behind? entry)) (database/editor:transaction e))])
    (apply database/look:notice
      (string-append "Stopped after " (%seconds-text entry) "."
        (cond [(database/runs:entry-left? entry) ""] [state ""] [undone? " The whole transaction was undone."] [else " Nothing was changed."]))
      #f
      (append
        (case (database/runs:entry-left? entry)
          [(maybe) (list (database/look:paragraph "What it had committed itself before that stays."))]
          [(some) (list (database/look:paragraph "What it had written before that stays."))]
          [else '()])
        (list
          (database/look:paragraph
            (case state
              [(failed) "The server takes nothing more in this transaction. Undo this statement and go on from before it, or roll back all of it."]
              [(open) "The transaction is open still, and what was done before in it stands."]
              [else (string-append "The connection is as it was, and no transaction is open." (if (and (failure? f) (string? (failure-code f))) (format " SQLSTATE ~a." (failure-code f)) ""))])))
        (if (eq? 'failed state)
            (list (database/look:buttons (if (database/editor:undoable? e) (database/look:button undo-statement "Undo this statement only" "C-c C-t z" "Undo this statement only  C-c C-t z") '()) (database/look:button roll-back "Roll back all" "C-c C-t k" "Roll back all  C-c C-t k")))
            '())))))

(define (%connect-again) (database/look:buttons (database/look:button choose-connection "Connect again" "C-c C-i" "Choose the connection, or connect again  C-c C-i")))

(define (%lost-transaction-text entry t)
  (case (transaction-state t)
    [(committed) "It was committed: what the transaction wrote is there."]
    [(undone) "It was in a transaction that was not committed, so none of that happened."]
    [(unknown) "Whether it was committed cannot be told. Look before you run any of it again."]
    [else (%asked-text t)]))

(define (%asked-text t)
  (let ([asked (transaction-asked t)])
    (cond
      [(eq? 'running asked) "The server is ending it, and is asked again until it is known."]
      [(condition? asked) (string-append "It could not be asked: " (database/look:failure-text asked) ". Do not run any of it again before it is known.")]
      [else "It is being asked. Do not run any of it again before it is known."])))

(define (%lost-notice entry)
  (let* ([f (database/runs:entry-failure entry)] [given-up? (eq? 'given-up (database/runs:entry-note entry))]
         [t (database/runs:entry-transaction entry)])
    (database/look:notice (if given-up? (format "Gave the connection up after ~a." (%seconds-text entry)) (format "The connection was lost after ~a." (%seconds-text entry))) 'failed
      (database/look:paragraph (if (and f (not given-up?)) (string-append (database/look:failure-text f) ".") "Tuna no longer waits for the server."))
      (database/look:paragraph
        (cond
          [(and t (not (and (database/runs:entry-plain-read? entry) (eq? 'undone (transaction-state t))))) (%lost-transaction-text entry t)]
          [(or (database/runs:entry-plain-read? entry) (database/runs:entry-part entry)) "The server ends the statement when it notices."]
          [else "It is not known whether it was done: the server may have finished the statement, or finish it still, and what it writes then stays. Look before you run it again: connect again, and select what it writes."]))
      (%connect-again))))

(define (%quoted-names entries) (database/connecting:join-with-and (map (lambda (entry) (string-append "“" (one-line (database/runs:entry-summary entry)) "”")) entries)))

(define (%loss-notice entry)
  (let* ([e (entry-editor entry)] [l (database/editor:loss e)] [t (database/editor:loss-transaction l)] [why (database/editor:loss-why l)] [at (database/look:clock-text (database/editor:loss-at l))]
         [code (if (and (failure? why) (string? (failure-code why))) (format " SQLSTATE ~a." (failure-code why)) "")] [said (if (failure? why) (database/look:paragraph (database/look:failure-text why)) '())])
    (define (ask-or-connect)
      (if (database/editor:unsettled? l) (database/look:buttons (database/look:button choose-connection "Ask the server again" "C-c C-i" "Connect again, and ask whether it was committed  C-c C-i")) (%connect-again)))
    (define (undone)
      (let ([entries (filter (lambda (other) (and (eq? t (database/runs:entry-transaction other)) (%undone? other) (not (database/runs:entry-taken-back? other)))) (%entries-beside entry))])
        (string-append "It was not committed, so " (if (null? entries) "nothing of it happened" (string-append (%quoted-names entries) " did not happen")) ". Connect again and run it from “begin”." code)))
    (cond
      [(database/editor:unanswered? l)
       (database/look:notice (format "The connection was lost at ~a, before the server said whether the transaction was committed." at) 'failed
         (database/look:paragraph
           (case (transaction-state t)
             [(undone) (string-append "Asked since, it says no. " (undone))]
             [(committed) "Asked since, it says yes. Nothing of it needs to be run again."]
             [(unknown) "Whether it was committed cannot be told from here. Look before you run any of it again."]
             [else (%asked-text t)]))
         said
         (ask-or-connect))]
      [(memq (transaction-state t) '(unsure unknown committed))
       (database/look:notice (format "The connection was lost at ~a, and the transaction with it." at) 'failed
         (database/look:paragraph (%lost-transaction-text entry t))
         said
         (ask-or-connect))]
      [else
       (let ([idle? (and (failure? why) (equal? "25P03" (failure-code why)))])
         (database/look:notice (if idle? (format "The server ended the transaction at ~a, after 10 minutes without a statement." at) (format "The connection was ~a at ~a, and the transaction with it." (if why "lost" "ended") at)) 'failed
           (database/look:paragraph (undone))
           (if idle? '() said)
           (%connect-again)))])))

(define (%running-notice entry)
  (let ([stopping (database/runs:entry-stopping entry)] [t (%running-text entry)] [notices (if (null? (database/runs:entry-notices entry)) '() (%notices-list entry))])
    (cond
      [stopping
       (database/look:notice (format "Stopping, after ~a" t) #f notices
         (database/look:paragraph (format "The database was asked to stop ~a s ago and has not answered yet. Stopping again gives up the connection: Tuna stops waiting, and the server ends the statement when it notices." (exact (floor (database/look:seconds-since stopping)))))
         (database/look:buttons (database/look:button stop "Give up the connection" "C-c C-k" "Give up the connection  C-c C-k")))]
      [(database/look:waiting-long? (database/runs:entry-since entry))
       (let ([connecting? (not (database/editor:connected? (entry-editor entry)))])
         (database/look:notice (if connecting? (format "Connecting to ~a, ~a" (database/editor:name (entry-editor entry)) t) (format "Running for ~a" t)) #f notices
           (if (or connecting? (pair? (database/runs:entry-notices entry))) '() (database/look:paragraph "Nothing has come back yet. Other buffers keep working; statements sent to this one wait their turn."))
           (database/look:buttons (database/look:button stop "Stop" "C-c C-k" "Stop  C-c C-k"))))]
      [else #f])))

(define (%skipped-notice entry)
  (let ([note (database/runs:entry-note entry)])
    (cond
      [(string? note) (database/look:notice "Not run." #f (database/look:paragraph note))]
      [(eq? 'refused note) (database/look:notice "Not run." #f (database/look:paragraph "You did not agree to what it would write. Nothing was changed."))]
      [else (database/look:notice "Not run." #f (database/look:paragraph "A statement before it did not run to its end."))])))

(define (%transaction-beside entry)
  (exists database/runs:entry-transaction (memq entry (reverse (%entries-beside entry)))))

(define (%foot g view)
  (let* ([results (of (database/grid:grid-buffer g))] [entry (and results (%results-entry results))])
    (and entry
         (case (let ([l (%loss-of entry)]) (if (and l (database/editor:loss-transaction l) (eq? (database/editor:loss-transaction l) (%transaction-beside entry))) 'gone (database/runs:entry-state entry)))
           [(gone) (%loss-notice entry)]
           [(running) (if (%has-columns? entry) (and (fx= 0 (database/grid:rows g)) (%running-notice entry)) (%running-notice entry))]
           [(waiting) (database/look:notice "Waiting for the statement before it." #f)]
           [(asking) (database/look:notice "It would write to production." #f (database/look:paragraph "Nothing was changed yet. It is run if you answer yes."))]
           [(skipped) (%skipped-notice entry)]
           [(failed) (%failed-notice entry)]
           [(stopped) (%stopped-notice entry)]
           [(lost) (%lost-notice entry)]
           [else
            (cond
              [(database/runs:entry-let-go? entry) (database/look:notice (format "~a, no longer kept." (plural (database/runs:entry-total entry) "row")) #f (database/look:paragraph "The results after it took their place in memory. Run it again to see them."))]
              [(not (%has-columns? entry))
               (let-values ([(first state paragraphs) (%said-of entry)])
                 (apply database/look:notice first state (append (map database/look:paragraph paragraphs) (if (pair? (database/runs:entry-notices entry)) (list (%notices-list entry)) '()))))]
              [(fx= 0 (database/grid:rows g)) (database/look:notice "No rows." #f)]
              [(database/runs:entry-more? entry)
               (let ([n (database/grid:rows g)] [total (database/runs:entry-total entry)])
                 (haml (:div.database-foot
                         (if (database/runs:entry-counted? entry)
                             (format "These are the first ~a of ~a rows. The others, ~a, were read and not kept." (grouped n) (grouped total) (size-text (database/runs:entry-left-out entry)))
                             (format "These are the first ~a rows, where reading stopped. There are more." (grouped n))))))]
              [else #f])]))))

;;; Commands

(commands:define-command (open-row)
  "Goes to the row shown at point in its own table, or the one a foreign key references."
  (let ([g (database/grid:here 'database/results:open-row)])
    (unless (database/grid:some-row? g) (error 'database/results:open-row "No row is here"))
    (let-values ([(i k) (database/grid:point-cell g (views:current))])
      (let* ([t (database/grid:grid-table g)] [r (database/table:relation t)] [index (database/grid:column-index g k)] [keys (relation-foreign-keys r)])
        (database/going:follow-key! 'database/results:open-row
          (cond
            [(database/table:foreign-key-of t index) index]
            [(null? keys) (error 'database/results:open-row "No column here is the key of a table, so the row leads nowhere")]
            [(null? (cdr keys)) (relation-column-index r (car (foreign-key-columns (car keys))))]
            [else (error 'database/results:open-row "The row is made of several tables’: go to a key, which has an arrow")]))))))

(define (%choose! results entry)
  (%results-chosen?-set! results #t)
  (%show-entry! results entry)
  (let* ([e (entry-editor entry)] [view (layout:find-view (database/editor:editor-buffer e))] [range (database/runs:entry-range entry)])
    (when (and view range) (pulse:highlight! view (list (list (car range) (cdr range)))))))

(define (%step! who n)
  (let* ([results (%here who)] [entries (database/runs:run-entries (run results))] [at (fx+ n (%number-of (%results-entry results) entries))])
    (unless (fx<= 0 at (fx- (length entries) 1)) (error who (if (> n 0) "This is the last statement" "This is the first statement")))
    (%choose! results (list-ref entries at))))

(commands:define-command (next-entry [n (commands:prefix-number)]) "Shows what the next statement gave." (%step! 'database/results:next-entry n))
(commands:define-command (previous-entry [n (commands:prefix-number)]) "Shows what the statement before gave." (%step! 'database/results:previous-entry (- n)))

(commands:define-command (choose-clicked [event (keys:command-event)])
  "Shows what the statement gave whose name was clicked."
  (let* ([posn (keys:event-start event)] [view (database/look:clicked-view posn)] [results (in view)])
    (%choose! results (list-ref (database/runs:run-entries (run results)) (string->number (views:posn-part posn))))))

(commands:define-command (keep)
  "Keeps this result as it is: the next statements run open another."
  (let ([results (%here 'database/results:keep)])
    (when (kept? results) (error 'database/results:keep "This result is kept already"))
    (when (database/runs:running (editor results)) (error 'database/results:keep "Its statements are running still"))
    (%results-kept?-set! results #t)
    (database/runs:forget-latest! (editor results))
    (buffers:rename! (%results-buffer results) (buffers:free-name (format "*results: ~a*" (about-text results))))
    (ask:message "Kept. The next run opens another")))

(define (editor-here who)
  (let ([results (in (views:current))]) (or (if results (editor results) (%editor-in (views:current))) (error who "No SQL buffer is here"))))

(hooks:define-hook editors "Called with a view; the first entry that returns the editor of the SQL buffer the view is about, and not #f, says whose it is.")

(commands:define-command (stop)
  "Asks the server to stop the statement that is running; a second time, gives up the connection."
  (let* ([e (editor-here 'database/results:stop)] [entry (database/runs:stop! e)])
    (ask:message (if (eq? 'given-up (database/runs:entry-note entry)) "Gave up the connection" "Stopping…"))))

(define %transaction!
  (case-lambda
    [(who verb) (%transaction! who verb "")]
    [(who verb rest)
     (let* ([e (editor-here who)] [sql (string-append verb rest)])
       (database/runs:send! e (list (database/runs:make-statement sql verb sql #f (database/runs:dialect-of e))) (buffers:version (database/editor:editor-buffer e)) (database/editor:era e))
       (show! e))]))

(commands:define-command (choose-connection)
  "Chooses the connection of the SQL these results are of, or connects again."
  (buffers:with-buffer (database/editor:editor-buffer (editor-here 'database/results:choose-connection)) (commands:run database/editor:choose-connection)))

(define (%need-transaction who)
  (let ([e (editor-here who)]) (unless (database/editor:transaction e) (error who "No transaction is open here")) e))

(commands:define-command (begin-transaction)
  "Begins a transaction, which the statements after it are part of until it is committed or rolled back."
  (when (database/editor:transaction (editor-here 'database/results:begin-transaction)) (error 'database/results:begin-transaction "A transaction is open already"))
  (%transaction! 'database/results:begin-transaction "begin"))
(commands:define-command (commit)
  "Commits the open transaction."
  (%need-transaction 'database/results:commit)
  (%transaction! 'database/results:commit "commit"))
(commands:define-command (roll-back)
  "Rolls the open transaction back: nothing of it happened."
  (%need-transaction 'database/results:roll-back)
  (%transaction! 'database/results:roll-back "rollback"))

(define (%savepoint-name e)
  (let loop ([n 1]) (let ([name (format "point_~a" n)]) (if (member name (database/editor:savepoints e)) (loop (fx+ n 1)) name))))

(commands:define-command (set-savepoint)
  "Sets a savepoint in the open transaction, to which it can be rolled back."
  (let ([e (%need-transaction 'database/results:set-savepoint)])
    (%transaction! 'database/results:set-savepoint "savepoint" (string-append " " (%savepoint-name e)))))

(commands:define-command (return-to-savepoint)
  "Undoes what was done in the transaction since a savepoint, the last by default."
  (let* ([e (%need-transaction 'database/results:return-to-savepoint)] [names (database/editor:savepoints e)])
    (when (null? names) (error 'database/results:return-to-savepoint "No savepoint is set"))
    (%transaction! 'database/results:return-to-savepoint
      "rollback" (string-append " to " (written-name postgres-dialect (if (null? (cdr names)) (car names) (ask:choice "Back to savepoint: " (map (lambda (n) (cons n n)) names))))))))

(commands:define-command (undo-statement)
  "Undoes the last statement of the open transaction alone, after which it goes on, a failed one too."
  (let* ([e (%need-transaction 'database/results:undo-statement)] [entry (database/runs:undo-last! e)])
    (ask:message (format "Undid “~a”. The transaction goes on" (database/runs:entry-summary entry)))))

(commands:define-command (run-again)
  "Runs the statement shown again, asking first where it wrote something."
  (let* ([results (%here 'database/results:run-again)] [entry (%results-entry results)] [e (editor results)] [era (database/editor:era e)])
    (when (left-behind? results)
      (error 'database/results:run-again
        (format "This ran on ~a, and ~a runs on ~a by now. C-c C-c in it runs the statement there" (database/connecting:subject-text (subject results)) (buffers:name (database/editor:editor-buffer e)) (database/editor:name e))))
    (cond [(database/editor:why-not e era) => (lambda (text) (error 'database/results:run-again text))])
    (when (or (database/runs:reads-only? entry) (ask:yes-or-no? (format "Run “~a” again? " (database/runs:entry-summary entry))))
      (database/runs:send-again! entry era)
      (show! e))))

(define (%error-entry results) (let ([entry (%results-entry results)]) (if (database/runs:error-position entry) entry (find database/runs:error-position (database/runs:run-entries (run results))))))

;; As next-error has it: there is one place at most.
(define (%next-error view n from)
  (let* ([results (in view)] [entry (and results (%error-entry results))])
    (unless entry (error 'next-error "No error is marked"))
    (let ([b (database/editor:editor-buffer (entry-editor entry))]) (next-error:visit-locus (%results-buffer results) b (database/runs:error-position entry) '()))))

(commands:define-command (go-to-error)
  "Goes to the place in the SQL that the error is about."
  (let ([results (%here 'database/results:go-to-error)])
    (next-error:select-buffer (%results-buffer results))
    (next-error:next-error 1)))

(define (%follow-end! entry)
  (let* ([e (entry-editor entry)] [results (%current e)])
    (when (and results (eq? 'failed (database/runs:entry-state entry)) (database/runs:error-position entry)) (next-error:select-buffer (%results-buffer results)))
    ;; Said to somebody who still looks at it.
    (when (and (memq (database/runs:entry-state entry) '(failed stopped)) (memq (views:buffer (layout:selected-view)) (list (database/editor:editor-buffer e) (and results (%results-buffer results)))))
      (ask:message (if (eq? 'stopped (database/runs:entry-state entry)) (string-append "Stopped after " (%seconds-text entry)) (database/look:failure-text (database/runs:entry-failure entry)))))))

(define (%message-text entry)
  (let ([f (database/runs:entry-failure entry)] [notices (map caddr (database/runs:entry-notices entry))])
    (fold-left (lambda (all line) (if (string=? all "") line (string-append all "\n" line))) ""
      (append (if f (cons (database/look:failure-text f) (filter values (if (failure? f) (list (failure-detail f) (failure-hint f) (failure-context f)) '()))) '()) notices))))

(define (message-here)
  (let* ([results (in (views:current))] [entry (and results (%results-entry results))] [text (if entry (%message-text entry) "")]) (and (not (string=? text "")) text)))

(commands:define-command (copy-message)
  "Copies the error or the notices of the statement shown."
  (let ([text (message-here)])
    (unless text (error 'database/results:copy-message "There is nothing to copy"))
    (kill-ring:push! (list text))
    (ask:message "Copied the message")))

;;; Before something is lost

(define (at-stake e)
  (let ([entry (database/runs:running e)] [name (database/editor:name e)] [buffer (buffers:name (database/editor:editor-buffer e))])
    (cond
      [(database/editor:transaction e) (format "~a has a transaction open on ~a, with ~a" buffer name (plural (transaction-count (database/editor:open-transaction e)) "statement"))]
      [(and entry (not (database/runs:reads-only? entry))) (format "~a is running “~a” on ~a" buffer (database/runs:entry-summary entry) name)]
      [else #f])))

(define (may-lose? e doing)
  (let ([stake (at-stake e)]) (or (not stake) (ask:yes-or-no? (format "~a. ~a and lose it? " stake doing)))))

(define (%ask-before-kill b) (let ([e (database/editor:of b)]) (or (not e) (may-lose? e "Kill the buffer"))))

(define (%ending-question verb)
  (let ([stakes (filter values (map at-stake (database/editor:all)))])
    (and (pair? stakes) (format "~a. Really ~a Tuna and lose ~a? " (database/connecting:join-with-and stakes) verb (if (null? (cdr stakes)) "it" "them")))))

(define (%ask-before-leaving subject doing discards?) (for-all (lambda (e) (or (not (equal? subject (database/editor:editor-subject e))) (may-lose? e doing))) (database/editor:all)))

(hooks:add! buffers:kill-queries %ask-before-kill)
(hooks:add! ending:questions %ending-question)
(hooks:add! database/connecting:leave-queries %ask-before-leaving)
(hooks:add! database/editor:leave-queries may-lose?)
(hooks:add! database/runs:changed %follow-run!)
(hooks:add! database/runs:statement-ended %follow-end!)
(hooks:add! database/grid:feet %foot)
(hooks:add! buffers:killed (lambda (b) (when (of b) (eq-hashtable-delete! %all b))))
(hooks:add! database/editor:killed (lambda (e) (for-each (lambda (r) (when (and (eq? e (editor r)) (not (kept? r))) (buffers:kill! (%results-buffer r)))) (%every))))
(keys:bind! entry-keymap "<mouse-1>" choose-clicked)
(keys:bind! entry-keymap "<double-mouse-1>" choose-clicked)
(database/look:ignore-presses! entry-keymap)
(tables:set! mode-icons:icons mode '(interface output))
