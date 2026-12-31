#!tuna
(import (tuna) (test) (test-runner) (automations) (automations runs) (pi client))

(define (statuses)
  (map automations/runs:run-status (automations/runs:of (automations:automation-id (car (automations:all))))))

(test "a run whose Pi is gone is interrupted, and another Pi that was started on its chat is ended"
  (test-runner:wait-until (lambda () (pair? (pi/client:chats))))
  (automations:tick!)
  (test-runner:wait-for-value '(interrupted) statuses)
  (test-runner:wait-until (lambda () (null? (pi/client:chats)))))
