#!tuna
(import (tuna) (test-runner) (options) (buffers) (files) (undo-log) (undo-log-test logs) (undo-log-test steps))

(options:set! undo-log:keep-log? (lambda (path) #t))

(define path (undo-log-test/logs:home-path "s.txt"))
(define given (call-with-input-file (undo-log-test/logs:home-path "steps") read))
(define end (caddr given))

;; files writes a file with a second link in place, not by a rename.
(define link (foreign-procedure "link" (string string) int))

(undo-log-test/logs:write-text! path (car given))
(when (cadddr given) (link path (string-append path ".link")))
(define b (files:visit path))
(for-each (lambda (step) (undo-log-test/steps:take! b step) (test-runner:wait-for-batch)) (cadr given))

(define (note-left!)
  (undo-log-test/steps:write-session! b (undo-log-test/logs:home-path "left")))

(define (kill-self!) ((foreign-procedure "kill" (int int) int) (get-process-id) 9))

(case (car end)
  [(exit)
   (undo-log-test/steps:take-all! b (cdr end))
   (note-left!)
   (exit)]
  [(crash)
   (note-left!)
   (undo-log-test/steps:wait-for-writes b)
   (undo-log-test/steps:take-all! b (cdr end))
   (kill-self!)]
  [(save-killed)
   (undo-log-test/steps:save-killed! files:save-buffer b (cadr end) (caddr end)
     (lambda (saves)
       (note-left!)
       (call-with-output-file (undo-log-test/logs:home-path "saves") (lambda (p) (write saves p)))
       (kill-self!)))])
