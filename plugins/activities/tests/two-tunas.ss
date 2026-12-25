#!tuna
(import (tuna) (test) (test-runner))

(define home (string-append (getenv "HOME") "/shared"))

(define (run file)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? "" errors)
    (check-equal? 0 status)))

(test "two Tunas importing one folder at once add each file once"
  (run "two/make.ss")
  (let ([other (spawn-task (lambda (restore) (run "two/import.ss")))])
    (run "two/import.ss")
    (test-runner:join other))
  (run "two/check.ss"))
