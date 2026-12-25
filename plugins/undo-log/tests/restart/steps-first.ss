#!tuna
(import (tuna) (test-runner) (options) (buffers) (files) (undo-log) (undo-log-test logs) (undo-log-test steps))

(options:set! undo-log:keep-log? (lambda (path) #t))

(define path (undo-log-test/logs:home-path "s.txt"))
(define given (call-with-input-file (undo-log-test/logs:home-path "steps") read))
(define end (caddr given))

(undo-log-test/logs:write-text! path (car given))
(define b (files:visit path))
(for-each (lambda (step) (undo-log-test/steps:take! b step) (test-runner:wait-for-batch)) (cadr given))

(define (note-left!)
  (undo-log-test/steps:write-session! b (undo-log-test/logs:home-path "left")))

(case (car end)
  [(exit)
   (undo-log-test/steps:take-all! b (cdr end))
   (note-left!)
   (exit)]
  [(crash)
   (note-left!)
   (undo-log-test/steps:wait-for-writes b)
   (undo-log-test/steps:take-all! b (cdr end))
   ((foreign-procedure "kill" (int int) int) (get-process-id) 9)])
