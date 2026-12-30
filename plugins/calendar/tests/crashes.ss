#!tuna
(import (tuna) (test) (test-runner))

(define home (string-append (getenv "HOME") "/crashed"))

(define (run file)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? "" (if (eqv? status 137) "" errors))
    status))

(test "a Tuna killed while it makes its database leaves none half made"
  (check-equal? 137 (run "crashes/creating.ss"))
  (check-equal? 0 (run "crashes/first.ss")))

(test "a Tuna killed inside the write of a new event, a change, a removal or an undo loses nothing"
  (for-each
    (lambda (crash)
      (check-equal? 137 (run crash))
      (check-equal? 0 (run "crashes/after.ss")))
    '("crashes/adding.ss" "crashes/changing.ss" "crashes/removing.ss" "crashes/undoing.ss")))

(test "a Tuna killed once a write is committed keeps the event"
  (check-equal? 137 (run "crashes/committed.ss"))
  (check-equal? 0 (run "crashes/after-committed.ss")))

(test "a Tuna killed while it moves the events off this computer leaves them there, none copied"
  (check-equal? 137 (run "crashes/moving-local.ss"))
  (check-equal? 0 (run "crashes/after-moving-local.ss")))
