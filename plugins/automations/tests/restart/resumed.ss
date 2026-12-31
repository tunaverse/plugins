#!tuna
(import (tuna) (test) (test-runner) (automations) (automations runs) (tables))

(tables:set! automations:actions 'test
  (automations:action (lambda (a) a) (lambda (a) "test") (lambda (a) #f) (lambda (run name a) (void)) (lambda (run data) #t) void))

(define (statuses)
  (map automations/runs:run-status (automations/runs:of (automations:automation-id (car (automations:all))))))

(test "another Tuna leaves a run of this one alone while it lives"
  (automations:tick!)
  (check-equal? '(running) (statuses))
  (let-values ([(status errors) (test-runner:run-file "beside.ss" (getenv "HOME"))])
    (check-equal? '(0 "") (list status errors)))
  (check-equal? '(running) (statuses)))
