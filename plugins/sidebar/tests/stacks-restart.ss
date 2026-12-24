#!tuna
(import (test) (test-runner))

(define home (string-append (getenv "HOME") "/stacks"))

(test "a stack outlasts restarts, and each start places what the configuration gained and drops what it lost"
  (for-each
    (lambda (step)
      (let-values ([(status errors) (test-runner:run-file (string-append "stacks/" step ".ss") home)])
        (check-equal? (list step 0 "") (list step status errors))))
    '("apart" "together" "same" "gained" "closed" "moved" "lost" "whole" "split" "whole" "renamed" "one")))
