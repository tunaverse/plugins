#!tuna
(import (tuna) (test) (test-runner) (automations) (automations runs) (pi client) (test-pi))

(define (statuses)
  (map automations/runs:run-status (automations/runs:of (automations:automation-id (car (automations:all))))))

(test "a run that had sent no prompt is interrupted"
  (test-runner:wait-until (lambda () (and (pair? (pi/client:chats)) (pi/client:chat-process (car (pi/client:chats))))))
  (let ([f (test-pi:fake (pi/client:chat-process (car (pi/client:chats))))])
    (automations:tick!)
    (test-runner:wait-for-value '(interrupted) statuses)
    (test-runner:wait-until (lambda () (null? (pi/client:chats))))
    (check (not (exists (lambda (r) (equal? (cdr (assoc "type" r)) "prompt")) (test-pi:sent-requests f))))))
