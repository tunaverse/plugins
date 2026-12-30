#!tuna
(import (tuna) (test) (test-runner))

(define home (string-append (getenv "HOME") "/shared"))

(define (run file)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? "" errors)
    (check-equal? 0 status)))

(test "two Tunas making one database and adding events at once keep every event"
  (let ([other (spawn-task (lambda (restore) (run "two/adding-a.ss")))])
    (run "two/adding-b.ss")
    (test-runner:join other))
  (run "two/all.ss"))
