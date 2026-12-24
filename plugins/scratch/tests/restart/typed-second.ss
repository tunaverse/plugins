#!tuna
(import (tuna) (test) (test-runner) (buffers) (commands) (document) (scratch) (undo))

(test-runner:wait-until (lambda () (buffers:find "*scratch*")))
(define a (buffers:find "*scratch*"))
(define (text) (document:text (buffers:document a)))

(test "after a crash a scratch buffer has every key of the run typed last, as one step of its history"
  (check-equal? "typed" (text))
  (buffers:with-buffer a (commands:run undo:undo 1))
  (check-equal? "" (text)))
