#!tuna
(import (tuna) (test-runner) (buffers) (commands) (document) (scratch) (undo) (scratch-test kept))

(test-runner:wait-until (lambda () (buffers:find "*scratch*")))
(define a (buffers:find "*scratch*"))
(define id (scratch-test/kept:id-of "*scratch*"))

(commands:define-command (add-letter letter)
  "Adds LETTER at the end of the buffer, joining the run before it as typing does."
  (undo:amalgamate!)
  (let ([end (- (document:length (buffers:document a)) 1)])
    (buffers:replace! a end end letter)))

(for-each
  (lambda (letter)
    (buffers:with-buffer a (commands:run add-letter letter))
    (scratch-test/kept:settle))
  '("t" "y" "p" "e" "d"))
(test-runner:wait-until (lambda () (= 5 (scratch-test/kept:edits id))))
((foreign-procedure "kill" (int int) int) ((foreign-procedure "getpid" () int)) 9)
