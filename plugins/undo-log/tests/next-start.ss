#!tuna
(import (tuna) (test) (property) (test-runner) (options) (hooks) (commands) (buffers) (files) (undo) (undo-log)
        (undo-log-test edits) (undo-log-test logs) (undo-log-test steps))

(options:set! undo-log:keep-log? (lambda (path) #t))

(property-cases 60)

(define names 0)

(define (new-path)
  (set! names (+ names 1))
  (undo-log-test/logs:home-path (format "~a.txt" names)))

(define (visited text)
  (let ([path (new-path)])
    (undo-log-test/logs:write-text! path text)
    (files:visit path)))

(define (copy! from to)
  (let ([bytes (call-with-port (open-file-input-port from) get-bytevector-all)])
    (call-with-port (open-file-output-port to)
      (lambda (p) (unless (eof-object? bytes) (put-bytevector p bytes))))))

;; A log does not name its file, so a copy of the two under another name
;; is what a start after a kill at this moment finds.
(define (copy-as-killed! b)
  (let ([from (files:path b)] [to (new-path)])
    (copy! from to)
    (when (undo-log-test/logs:logged? from)
      (copy! (undo-log-test/logs:log-of from) (undo-log-test/logs:log-of to)))
    to))

(define (start-again path)
  (commands:run undo-log-test/steps:rest)
  (files:visit path))

(define (redone-and-session b)
  (let ([redone (undo-log-test/steps:redone b)])
    (list redone (undo-log-test/steps:session b))))

(define (check-each-start limit start steps)
  (let ([b #f])
    (after-case
      (lambda ()
        (when b (buffers:kill! b))
        (options:set! undo:limit (options:default undo:limit))))
    (options:set! undo:limit limit)
    (check-equal? '()
      (test-runner:shown-reports-during
        (lambda ()
          (commands:run undo-log-test/steps:rest)
          (set! b (visited start))
          (for-each
            (lambda (step)
              (cond
                [(eq? (car step) 'crash)
                 (undo-log-test/steps:wait-for-writes b)
                 (let ([left (redone-and-session b)])
                   (undo-log-test/steps:take-all! b (cdr step))
                   (let ([next (start-again (copy-as-killed! b))])
                     (buffers:kill! b)
                     (set! b next)
                     (check-equal? left (redone-and-session b))))]
                [else
                 (undo-log-test/steps:take! b step)
                 (test-runner:wait-for-batch)]))
            (append steps '((crash)))))))))

(define start (string-of undo-log-test/steps:letter 0 3))

(define (steps edit)
  (list-of (weighted (cons 5 edit) (cons 2 (undo-log-test/steps:save-during edit)) (cons 1 undo-log-test/steps:crash)) 1 20))

(test "the next start shows the text as it was left, with its history"
  (check-property ([start start] [steps (steps undo-log-test/steps:edit)])
    (check-each-start (options:default undo:limit) start steps)))

(test "a history trimmed to its limit still gives the next start the text as it was left"
  (check-property ([start start] [steps (steps undo-log-test/steps:separate-edit)])
    (check-each-start 100 start steps)))

(define (run-steps! b steps)
  (for-each (lambda (step) (undo-log-test/steps:take! b step) (test-runner:wait-for-batch)) steps))

(define (shown b) (list (undo-log-test/steps:text b) (buffers:modified? b)))

(define (after-steps steps)
  (let ([b (visited "")])
    (run-steps! b steps)
    b))

;; A log that does not fit its file is set aside with a warning.
(define (set-aside-during thunk)
  (check-equal? '(undo-log) (map condition-who (test-runner:reports-during thunk 1))))

(define (next-after steps)
  (let ([b (after-steps steps)])
    (undo-log-test/steps:wait-for-writes b)
    (start-again (copy-as-killed! b))))

(define (shown-next-after steps)
  (let ([next #f])
    (set-aside-during (lambda () (set! next (next-after steps))))
    (shown next)))

(test "known: files reads back a byte-order mark typed first, or a CR typed before every line feed, as no text, so what is typed after the save is set aside"
  (check-equal? '("" #f) (shown-next-after '((type "\xFEFF;") (save) (type "a"))))
  (check-equal? '("\n" #f) (shown-next-after '((type "\r\n") (save) (type "a")))))

(test "what is typed during a save, after undo has left the text being written, comes back though the history is over its limit"
  (options:set! undo:limit 60)
  (check-equal? '("b" #t) (shown (next-after '((insert 0 "a") (save (undo 1) (insert 0 "b"))))))
  (options:set! undo:limit (options:default undo:limit)))

(test "known: a kill after a save wrote the file and before the log says so sets aside what was typed during the save"
  (let ([b (after-steps '((type "a")))] [killed #f])
    (define (kill! b) (set! killed (copy-as-killed! b)))
    (undo-log-test/steps:wait-for-writes b)
    (hooks:add! files:after-save kill!)
    (undo-log-test/steps:take! b '(save (type "b")))
    (hooks:remove! files:after-save kill!)
    (set-aside-during (lambda () (set! killed (start-again killed))))
    (check-equal? '(("ab" #t) ("a" #f)) (list (shown b) (shown killed)))))

(test "after the next start, redo takes the branch undo last left"
  (let ([next (next-after '((insert 0 "a") (undo 1) (insert 0 "b") (go-to 1) (undo 1)))])
    (undo-log-test/steps:take! next '(redo 1))
    (check-equal? '("a" #t) (shown next))))
