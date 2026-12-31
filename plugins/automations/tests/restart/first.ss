#!tuna
(import (tuna) (test-runner) (automations) (automations runs) (tables))

(tables:set! automations:actions 'test
  (automations:action (lambda (a) a) (lambda (a) "test") (lambda (a) #f) (lambda (run name a) (void)) (lambda (run data) #f) void))

(define id (automations:add! "job" "every 30 minutes" '(test)))

;; The newest is removed, and its id stays used after the restart.
(let ([removed (automations:add! "removed" "every 30 minutes" '(test))])
  (automations:remove! removed)
  (call-with-output-file "removed" (lambda (p) (write removed p))))

(define due (automations:automation-next (automations:find-automation id)))

(automations:tick! due)
(test-runner:wait-for-batch)

(call-with-output-file "due" (lambda (p) (write due p)))
(call-with-output-file "database" (lambda (p) (write automations/runs:database-file p)))
