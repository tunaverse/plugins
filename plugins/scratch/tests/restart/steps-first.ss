#!tuna
(import (tuna) (test-runner) (buffers) (scratch-test kept) (undo-log-test steps))

(test-runner:wait-until (lambda () (buffers:find "*scratch*")))
(define a (buffers:find "*scratch*"))
(define given (call-with-input-file "steps" read))
(define end (cadr given))

(for-each (lambda (step) (undo-log-test/steps:take! a step) (test-runner:wait-for-batch)) (car given))

(case (car end)
  [(exit)
   (undo-log-test/steps:take-all! a (cdr end))
   (undo-log-test/steps:write-session! a "left")]
  [(crash)
   (undo-log-test/steps:write-session! a "left")
   (scratch-test/kept:wait-for-writes)
   (undo-log-test/steps:take-all! a (cdr end))
   ((foreign-procedure "kill" (int int) int) (get-process-id) 9)])
