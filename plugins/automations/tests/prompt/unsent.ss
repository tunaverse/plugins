#!tuna
(import (tuna) (test) (test-runner) (automations) (automations runs) (pi client) (test-pi))

(define (statuses)
  (map automations/runs:run-status (automations/runs:of (automations:automation-id (car (automations:all))))))

(test "a run that had sent no prompt is interrupted"
  (test-runner:wait-until (lambda () (pair? (pi/client:chats))))
  (automations:tick!)
  (test-runner:wait-for-value '(interrupted) statuses)
  (let* ([chat (car (pi/client:chats))] [sent (test-pi:sent-requests (test-pi:fake (pi/client:chat-process chat)))])
    (check (not (exists (lambda (r) (equal? (cdr (assoc "type" r)) "prompt")) sent)))
    (pi/client:stop! chat)))
