#!tuna
(import (test) (test-runner))

(define home (string-append (getenv "HOME") "/sections"))

(test "a panel's sections outlast restarts, and each start places what the configuration gained and drops what it lost"
  (for-each
    (lambda (step)
      (let-values ([(status errors) (test-runner:run-file (string-append "sections/" step ".ss") home)])
        (check-equal? (list step 0 "") (list step status errors))))
    '("made" "kept" "gained" "lost" "joined" "parted")))
