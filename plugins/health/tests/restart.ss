#!tuna
(import (tuna) (test) (test-runner))

(define home (string-append (getenv "HOME") "/kept"))

(define (run file)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? "" errors)
    (check-equal? 0 status)))

(test "what one Tuna stored, the next one has and takes no second time, unless its layout is older"
  (run "restart/first.ss")
  (run "restart/second.ss")
  (run "restart/third.ss"))
