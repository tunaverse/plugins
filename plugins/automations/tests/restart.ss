#!tuna
(import (tuna) (test) (test-runner) (automations runs) (sqlite))

(define home (string-append (getenv "HOME") "/restarted"))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(test "runs and automations are there after a restart"
  (test-runner:make-home! home "restart/init.ss")
  (passes "restart/first.ss" home)
  (passes "restart/second.ss" home))

(test "a run is interrupted though another program has the pid its Tuna had"
  (let ([home (string-append (getenv "HOME") "/reused")])
    (test-runner:make-home! home "restart/init.ss")
    (passes "restart/first.ss" home)
    (let ([db (sqlite-open (call-with-input-file (string-append home "/database") read))])
      (sqlite-execute db "update run set pid = 1")
      (sqlite-close db))
    (passes "restart/second.ss" home)))

(test "a run that one Tuna took over is left to it by another beside it"
  (let ([home (string-append (getenv "HOME") "/beside")])
    (test-runner:make-home! home "restart/init.ss")
    (passes "restart/first.ss" home)
    (passes "restart/resumed.ss" home)))
