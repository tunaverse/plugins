#!tuna
(import (tuna) (test) (test-runner) (acp client))

(define (at name) (string-append (getenv "HOME") "/" name))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? "" errors)
    (check-equal? 0 status)))

(test "a turn that a quit of Tuna cut off is told by the next start, one that had ended is not, and the start after that tells neither"
  (passes "interrupted/first.ss" (at "quit"))
  (passes "interrupted/second.ss" (at "quit"))
  (passes "interrupted/third.ss" (at "quit")))

(test "so is one that a kill of Tuna cut off, also while the agent waited for a permission"
  (let-values ([(status errors) (test-runner:run-file "interrupted/killed.ss" (at "killed"))])
    (check (not (eqv? 0 status))))
  (passes "interrupted/second.ss" (at "killed")))
