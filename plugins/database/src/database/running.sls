#!tuna
(plugin (database running))
(import (buffers) (document) (views) (layout) (commands) (keys) (tables) (icons) (haml) (pulse) (sql)
        (only (sql statements) split-statements statement-start statement-code-start statement-end statement-kind statement-verb statement-summary statement-words unrunnable)
        (database look) (database editor) (database runs) (database results) (database asking))

(define (%here who) (let ([b (buffers:current)]) (database/editor:need-sql! who b) b))

(define (%region view) (let ([bounds (views:region-bounds view)]) (and (pair? bounds) (car bounds))))

;;; What is run

(define (%refuse who reason line)
  (error who
    (format
      (case reason
        [(psql-command) "Line ~a is a command of psql, which only psql runs"]
        [(shell-command) "Line ~a is a command of the sqlite3 shell, which only that runs"]
        [(copy-from-stdin) "Line ~a is a COPY from the client, with its data in the file, which psql runs"]
        [else "Line ~a is a COPY to the client, which psql runs"])
      line)))

;; COPY … TO STDOUT, whose rows a client is to take.
(define (%copies-out? text s dialect)
  (and (eq? dialect 'postgres)
       (let ([words (statement-words text s dialect)])
         (and (pair? words) (string=? "copy" (car words)) (cond [(member "to" words) => (lambda (rest) (and (pair? (cdr rest)) (string=? "stdout" (cadr rest))))] [else #f])))))

(define (%line-of text index) (let loop ([i 0] [line 1]) (if (fx= i index) line (loop (fx+ i 1) (if (char=? #\newline (string-ref text i)) (fx+ line 1) line)))))

(define (%statements-of who b text from dialect statements)
  (let ([bad (or (unrunnable text statements) (exists (lambda (s) (and (%copies-out? text s dialect) (cons 'copy-to-stdout (%line-of text (statement-code-start s))))) statements))] [doc (buffers:document b)])
    (when bad (%refuse who (car bad) (fx+ (cdr bad) (document:line doc (sql:buffer-position b from)) -1)))
    (map (lambda (s)
           (database/runs:make-statement (substring text (statement-code-start s) (statement-end s)) (or (statement-verb text s dialect) "") (statement-summary text s dialect)
             (buffers:anchor b (sql:buffer-position b (fx+ from (statement-code-start s)))) dialect))
         statements)))

(define (%split who b from to dialect)
  (let* ([doc (buffers:document b)] [text (document:text doc from to)]) (%statements-of who b text (sql:buffer-index b from) dialect (split-statements text dialect))))

(define (statements who b from to) (%split who b from to (database/runs:dialect-of (database/editor:of b))))

(define (statement-here view)
  (let* ([b (views:buffer view)] [s (sql:statement-at-position b (views:point view))])
    (and s (cons (sql:buffer-position b (statement-start s)) (sql:buffer-position b (statement-end s))))))

(define (meant view) (or (%region view) (statement-here view)))

;; The server would only refuse it.
(define (%check-transaction! who e statements)
  (when (and (eq? 'failed (database/editor:transaction e)) (not (member (database/runs:statement-verb (car statements)) '("rollback" "abort" "commit" "end"))))
    (error who
      (string-append "The transaction has failed, and the server takes nothing more in it. "
        (if (database/editor:undoable? e) "C-c C-t z undoes the last statement alone, " "") "C-c C-t k rolls it back"))))

(define (run-range! who b from to)
  (let* ([e (or (database/editor:need! b) (error who "No connection was chosen"))] [era (database/editor:era e)] [version (buffers:version b)] [statements (statements who b from to)])
    (when (null? statements) (error who "No statement is here"))
    (cond [(database/editor:why-not e era) => (lambda (text) (error who text))])
    (%check-transaction! who e statements)
    (database/runs:send! e (database/asking:with-values e statements era) version era)
    (database/results:show! e)))

(commands:define-command (run-statement)
  "Runs the statement at point, or those of the region, on the buffer's connection."
  (let ([b (%here 'database/running:run-statement)] [view (views:current)])
    ;; Which statement it is can hang on the dialect, and so on the
    ;; connection.
    (unless (database/editor:need! b) (error 'database/running:run-statement "No connection was chosen"))
    (unless (eq? b (views:buffer view)) (error 'database/running:run-statement "The view shows another buffer by now"))
    (let ([range (or (meant view) (error 'database/running:run-statement "No statement is here"))])
      (unless (%region view) (pulse:highlight! view (list (list (car range) (cdr range)))))
      (run-range! 'database/running:run-statement b (car range) (cdr range)))))

(commands:define-command (run-buffer)
  "Runs every statement of the buffer, one after the other, up to one that fails."
  (let* ([b (%here 'database/running:run-buffer)] [doc (buffers:document b)])
    (run-range! 'database/running:run-buffer b (sql:buffer-position b 0) (sql:buffer-position b (string-length (sql:buffer-text b))))))

(commands:define-command (run-clicked [event (keys:command-event)])
  "Runs the statement beside whose first line the button was clicked."
  (let ([view (views:posn-view (keys:event-start event))])
    (layout:select! view)
    (views:with-view view (commands:run run-statement))))

(commands:define-command (show-results)
  "Goes to the results of the buffer's statements, and from there back to the SQL."
  (let ([e (database/results:editor-here 'database/running:show-results)] [here (buffers:current)])
    (layout:select!
      (if (eq? here (database/editor:editor-buffer e))
          (database/results:show! e)
          (let ([b (database/editor:editor-buffer e)]) (or (layout:reuse-view b) (layout:display-buffer b)))))))

;;; Beside the text

(tables:define-table run-keymap "Clicks on the button beside the statement at point.")

(define (%draw-mark node view)
  (case (document:node-attribute node 'what)
    [(run) (haml (:button.database-gutter ([type "button"] [tabindex "-1"] [title "Run this statement  C-c C-c"] [data-tuna-at (views:keymap-mark run-keymap)]) (icons:icon 'play "▷")))]
    [(running) (haml (:span.database-gutter-mark ([title "Running"]) (icons:icon 'loading "running")))]
    [else (haml (:span.database-gutter))]))

(buffers:define-kind %mark (content atom) (inline) (draw %draw-mark))

(define (%running-line b doc)
  (let* ([e (database/editor:of b)] [entry (and e (database/runs:running e))] [range (and entry (database/runs:entry-range entry))]) (and range (document:line doc (car range)))))

(define (%lines view)
  (let* ([b (views:buffer view)] [doc (buffers:document b)] [range (meant view)])
    (if range (values doc (document:line doc (car range)) (document:line doc (if (fx> (cdr range) (car range)) (fx- (cdr range) 1) (cdr range)))) (values doc #f #f))))

(define (%tied view) (let ([b (views:buffer view)]) (and b (database/editor:of b) b)))

(define (%buttons view client start end)
  (let ([b (%tied view)])
    (and b
         (let-values ([(doc first last) (%lines view)])
           (let* ([running (%running-line b doc)] [shown? (lambda (line) (and line (fx<= (document:line doc start) line (document:line doc end))))]
                  [mark (lambda (line what) (list (document:line-start doc line) (%mark (list (cons 'what what)))))])
             (append
               (if (shown? running) (list (mark running 'running)) '())
               (if (and (shown? first) (not (eqv? first running))) (list (mark first 'run)) '())))))))

(define (%along view client start end)
  (let ([b (%tied view)])
    (and b
         (let-values ([(doc first last) (%lines view)])
           (if (not first)
               '()
               (let loop ([line (fxmin last (document:line doc end))] [acc '()])
                 (if (fx< line (fxmax first (document:line doc start)))
                     acc
                     (loop (fx- line 1) (cons (list (document:line-start doc line) (%mark '((what . line)))) acc)))))))))

(tables:set! views:gutter-sources %buttons (views:gutter-column 20 "database-run" 2))
(tables:set! views:gutter-sources %along (views:gutter-column 20 "database-statement" 0))
(keys:bind! run-keymap "<mouse-1>" run-clicked)
(keys:bind! run-keymap "<double-mouse-1>" keys:ignore)
(database/look:ignore-presses! run-keymap)
