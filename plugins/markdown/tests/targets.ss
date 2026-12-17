(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (views) (layout) (syntax-highlighting)
        (options) (minibuffer) (commands) (keys) (markdown) (markdown-test commands) (markdown-test source) (views-test page))

(define page (views-test/page:open 400))

(define (view) (layout:selected-view))

(define (text-of b) (document:text (buffers:document b)))

(define (filler n)
  (let loop ([i n] [acc ""])
    (if (= i 0) acc (loop (- i 1) (string-append "Line " (number->string i) " of the text between.\n" acc)))))

(define table-a "| a | b |\n|---|---|\n| 1@ | 2 |\n| 3 | 4 |\n")

(define table-b "| c | d |\n|---|---|\n| 5 | 6 |\n| 7 | 8 |\n")

(define two-tables (string-append table-a "\n" (filler 60) "\n" table-b))

(define table-b-first-row-line 69)

(define (start-of text b) (let ([whole (text-of b)]) (let loop ([i 0]) (if (string=? text (substring whole i (+ i (string-length text)))) i (loop (+ i 1))))))

;; The batch whose end finds the parse ready resumes the command waiting
;; for it, which then runs after any task queued before.
(define (press-during-wait! b keys at-wait)
  (let* ([typed (buffers:version b)] [armed #t]
         [run (lambda (ended)
                (when (and armed (> (buffers:version b) typed)
                           (eqv? (syntax-highlighting:data-version b) (buffers:version b)))
                  (set! armed #f)
                  (at-wait))
                (ended))])
    (advice-add! batch-ended run)
    (let ([reported (test-runner:reports-during
                      (lambda ()
                        (test-user:press-together! (views-test/page:client page) keys)
                        (test-runner:wait-until (lambda () (not armed)))
                        (markdown-test/source:settled b)
                        (test-user:settle)))])
      (advice-remove! batch-ended run)
      (map condition-message reported))))

(define (rest-at! line) (views-test/page:report! page (view) line 0 #t) (test-user:settle))

(test "a table command whose key came before a hand's scroll acts on the table it was given, not on the one the scroll brought point to"
  (let ([b (markdown-test/commands:show! two-tables #\@)])
    (rest-at! 1)
    (let ([at (views:point (view))])
      (rest-at! table-b-first-row-line)
      (check-equal? 21 (- (views:point (view)) (start-of table-b b)))
      (views:set-point! (view) at))
    (rest-at! 1)
    (check-equal? '() (press-during-wait! b "x C-c S-<up>" (lambda () (views-test/page:report! page (view) table-b-first-row-line 0 #t))))
    (check-equal? (string-append "| a | b |\n|---|---|\n| 3 | 4 |\n\n" (filler 60) "\n" table-b) (text-of b))
    (check (< (views:point (view)) (start-of table-b b)))))

(test "a command whose view shows another buffer once its parse is ready refuses, and edits neither buffer"
  (let* ([b (markdown-test/commands:show! "a **b|c** d\n")]
         [other (buffers:make (buffers:free-name "other") "e f\n")])
    (check-equal? '("The view no longer shows the buffer the command was given")
                  (press-during-wait! b "x C-c C-s b"
                    (lambda () (spawn-task (lambda (restore) (views:set-buffer! (view) other))))))
    (check-equal? "a **bxc** d\n" (text-of b))
    (check-equal? "e f\n" (text-of other))
    (views:set-buffer! (view) b)))

(test "a command whose view gained a cursor while it waited for the parse refuses, and edits nothing"
  (let ([b (markdown-test/commands:show! "a **b|c** d\n")])
    (check-equal? '("The view's cursors changed while the command waited")
                  (press-during-wait! b "x C-c C-s b"
                    (lambda () (spawn-task (lambda (restore) (views:add-cursor! (view) 1))))))
    (check-equal? "a **bxc** d\n" (text-of b))
    (views:remove-cursor! (view) (cadr (views:cursors (view))))))

(test "a command that places point leaves a cursor that was on a row's upstream side with a pixel goal downstream, with no goal"
  (markdown-test/commands:show! "one t|wo three\n")
  (let ([c (car (views:cursors (view)))])
    (views:set-cursor-side! c -1)
    (views:set-cursor-goal-x! c 12.5)
    (test-user:press! (views-test/page:client page) "C-c C-s b")
    (check-equal? "one **two** three\n" (text-of (views:buffer (view))))
    (check-equal? '(1 #f #f) (list (views:cursor-side c) (views:cursor-goal c) (views:cursor-goal-x c)))))

(test "a table command whose view was narrowed to another table while it waited refuses, and edits neither"
  (let ([b (markdown-test/commands:show! two-tables #\@)])
    (check-equal? '("The view no longer holds the place the command was given")
                  (press-during-wait! b "x C-c S-<up>"
                    (lambda ()
                      (spawn-task
                        (lambda (restore)
                          (views:narrow! (view) (start-of table-b b) (+ (start-of table-b b) (string-length table-b))))))))
    (views:widen! (view))
    (check-equal? (string-append "| a | b |\n|---|---|\n| 1x | 2 |\n| 3 | 4 |\n\n" (filler 60) "\n" table-b) (text-of b))))

(test "where point stays after text inserted at it, a command acts after text another page inserted there while it waited"
  (let ([b (markdown-test/source:markdown-buffer "after.md" "one two\n")])
    (buffers:with-buffer b (options:set-local! views:point-after-insertion? #t))
    (layout:switch-to-buffer b)
    (views:set-point! (view) 5)
    (markdown-test/source:settled b)
    (test-user:settle)
    (check-equal? '()
                  (press-during-wait! b "x DEL C-c C-s b"
                    (lambda () (spawn-task (lambda (restore) (buffers:replace! b 5 5 "zz "))))))
    (check-equal? "one zz **two**\n" (text-of b))))

(define (starts-with? s prefix)
  (and (>= (string-length s) (string-length prefix)) (string=? prefix (substring s 0 (string-length prefix)))))

(define edited #f)

(commands:define-command (answer-after-edit)
  "Inserts A at the start of the buffer under test and answers the open question, in one task."
  (buffers:replace! edited 1 1 "A")
  (minibuffer:exit))

(define (answer! client answer)
  (let ([p (minibuffer:current-prompt)])
    (minibuffer:set-input! p answer)
    (test-user:press! client "RET")
    (test-runner:wait-until (lambda () (not (eq? p (minibuffer:current-prompt)))))))

;; The edit and the answer run in one task, which queues the command's
;; continuation before the batch's end starts the parse of the edit; a
;; job's result comes in a later task, so the command meets the edit
;; unread and waits, and is still waiting, its link not inserted, when
;; that parse arrives.
(test "a link inserted after a wait for the parse goes where its anchors are once the wait ends, past text inserted before it meanwhile"
  (let* ([b (markdown-test/commands:show! "see |here\n")] [client (views-test/page:client page)]
         [typed #f] [armed #t] [waiting? #f]
         [run (lambda (ended)
                (when (and armed (> (buffers:version b) typed)
                           (eqv? (syntax-highlighting:data-version b) (buffers:version b)))
                  (set! armed #f)
                  (set! waiting? (not (starts-with? (text-of b) "Asee [t][r]")))
                  (spawn-task (lambda (restore) (buffers:replace! b 1 1 "B"))))
                (ended))])
    (test-user:press! client "C-c C-l")
    (for-each (lambda (answer) (answer! client answer)) '("[r]" "t" "u"))
    (set! edited b)
    (set! typed (buffers:version b))
    (advice-add! batch-ended run)
    (keys:run-as-input (test-user:client) answer-after-edit)
    (test-runner:wait-until (lambda () (not armed)))
    (markdown-test/source:settled b)
    (test-user:settle)
    (advice-remove! batch-ended run)
    (check waiting?)
    (check (starts-with? (text-of b) "BAsee [t][r]here\n"))))

(test "a link inserted at point goes at point, before or after text another page inserted there during the questions, as point stays"
  (for-each
    (lambda (after? expected)
      (let ([b (markdown-test/source:markdown-buffer "insert.md" "see here\n")] [client (views-test/page:client page)])
        (buffers:with-buffer b (options:set-local! views:point-after-insertion? after?))
        (layout:switch-to-buffer b)
        (views:set-point! (view) 5)
        (markdown-test/source:settled b)
        (test-user:settle)
        (test-user:press! client "C-c C-l")
        (answer! client "u")
        (buffers:replace! b 5 5 "extra ")
        (answer! client "t")
        (answer! client "")
        (markdown-test/source:settled b)
        (test-user:settle)
        (check-equal? expected (text-of b))))
    '(#f #t)
    '("see [t](u)extra here\n" "see extra [t](u)here\n")))

(test "a link command whose region's text another page changed during the questions refuses, and changes nothing more"
  (let ([b (markdown-test/commands:show! "x ^abc@ def\n" #\@)] [client (views-test/page:client page)])
    (let ([reported (test-runner:reports-during
                      (lambda ()
                        (test-user:press! client "C-c C-l")
                        (answer! client "u")
                        (buffers:replace! b 4 5 "B")
                        (answer! client "t")
                        (answer! client "")
                        (markdown-test/source:settled b)
                        (test-user:settle)))])
      (check-equal? '("The text the command was given changed while it waited") (map condition-message reported))
      (check-equal? "x aBc def\n" (text-of b)))))

(test "a table command whose row another page deleted while it waited refuses, and the next row stays"
  (let ([b (markdown-test/commands:show! two-tables #\@)])
    (check-equal? '("The text at the command's place was deleted while it waited")
                  (press-during-wait! b "x C-c S-<up>"
                    (lambda () (spawn-task (lambda (restore) (buffers:replace! b 21 32 ""))))))
    (check-equal? (string-append "| a | b |\n|---|---|\n| 3 | 4 |\n\n" (filler 60) "\n" table-b) (text-of b))))

(test "a box toggled after a wait for the parse reads the text as it is then, though text inserted before the box moved it"
  (let* ([b (markdown-test/commands:show! "- [@ ] x\n" #\@)] [typed (buffers:version b)] [armed #t]
         [run (lambda (ended)
                (when (and armed (> (buffers:version b) typed)
                           (eqv? (syntax-highlighting:data-version b) (buffers:version b)))
                  (set! armed #f)
                  (spawn-task (lambda (restore) (buffers:replace! b 1 1 "a\n\n"))))
                (ended))])
    (advice-add! batch-ended run)
    (buffers:replace! b 8 8 "y")
    (views:with-view (view) (keys:run-as-input (test-user:client) markdown:toggle-gfm-checkbox-button))
    (test-runner:wait-until (lambda () (not armed)))
    (markdown-test/source:settled b)
    (test-user:settle)
    (advice-remove! batch-ended run)
    (check-equal? "a\n\n- [x] xy\n" (text-of b))))

(test "C-c C-d on a definition several links use refuses when its view shows another buffer once a link is chosen"
  (let* ([b (markdown-test/commands:show! "See [a][r] and [b][r].\n\n[r]: https://x|.example\n")] [v (view)]
         [other (markdown-test/source:markdown-buffer "other.md" "x\n")]
         [reported (test-runner:reports-during
                     (lambda ()
                       (test-user:press! "C-c C-d")
                       (views:set-buffer! v other)
                       (answer! (test-user:client) "b (line 1)")
                       (test-user:settle)))])
    (check-equal? '("The view no longer shows the buffer the command was given") (map condition-message reported))
    (check (eq? other (views:buffer v)))
    (views:set-buffer! v b)))
