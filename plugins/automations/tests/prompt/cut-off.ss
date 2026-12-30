#!tuna
(import (tuna) (test) (test-runner) (automations) (automations runs) (pi client))

(define (statuses)
  (map automations/runs:run-status (automations/runs:of (automations:automation-id (car (automations:all))))))

(test "a run whose Pi is gone is interrupted, and no other is started"
  (test-runner:wait-until (lambda () (pair? (pi/client:chats))))
  (automations:tick!)
  (test-runner:wait-for-value '(interrupted) statuses)
  (check-equal? 1 (length (pi/client:chats)))
  (pi/client:stop! (car (pi/client:chats))))
