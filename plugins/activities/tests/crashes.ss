#!tuna
(import (tuna) (test) (test-runner))

(define home (string-append (getenv "HOME") "/crashed"))

(define (run file)
  (let-values ([(status errors) (test-runner:run-file file home)])
    status))

(test "a Tuna killed between the file and its rows, or inside their transaction, loses nothing: the next import completes"
  (check-equal? 137 (run "crashes/between.ss"))
  (check-equal? 137 (run "crashes/inside.ss"))
  (check-equal? 0 (run "crashes/after.ss")))

(test "quitting during an import ends at once, with nothing added"
  (check-equal? 0 (run "crashes/quit.ss"))
  (check-equal? 0 (run "crashes/nothing-added.ss")))
