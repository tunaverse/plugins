#!tuna
(import (tuna) (test) (test-runner) (automations) (automations runs) (tables))

(define started 0)

(tables:set! automations:actions 'test
  (automations:action (lambda (a) a) (lambda (a) "test") (lambda (a) #f)
    (lambda (run name a) (set! started (+ started 1))) (lambda (run data) #f) void))

(test "a run that Tuna stopped during is interrupted, and is not run again"
  (let ([id (automations:automation-id (car (automations:all)))] [due (call-with-input-file "due" read)])
    (automations:tick! due)
    (test-runner:wait-for-batch)
    (check-equal? '(interrupted) (map automations/runs:run-status (automations/runs:of id)))
    (check-equal? 0 started)
    (check-equal? (+ due 1800) (automations:automation-next (automations:find-automation id)))))

(test "an id is used once, though the automation that had it was removed before the restart"
  (let ([id (automations:add! "another" "every 30 minutes" '(test))])
    (check (> id (call-with-input-file "removed" read)))
    (automations:remove! id)
    (check (> (automations:add! "another" "every 30 minutes" '(test)) id))))
