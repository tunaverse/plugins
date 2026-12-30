#!tuna
(import (tuna) (test) (test-runner) (automations) (automations runs) (pi client) (test-pi))

(define (statuses)
  (map automations/runs:run-status (automations/runs:of (automations:automation-id (car (automations:all))))))

(test "a run whose Pi outlived Tuna goes on, and ends with its turn"
  (test-runner:wait-until (lambda () (pair? (pi/client:chats))))
  (automations:tick!)
  (let ([chat (car (pi/client:chats))] [message (test-pi:assistant-message "stop" (test-pi:text-block "done"))])
    (check-equal? '(running) (statuses))
    (test-runner:wait-for-value 'thinking (lambda () (pi/client:chat-activity chat)))
    (test-pi:say! (test-pi:fake (pi/client:chat-process chat))
      (test-pi:event "message_start" (cons "message" message))
      (test-pi:event "message_end" (cons "message" message))
      (test-pi:event "agent_settled"))
    (test-runner:wait-for-value '(finished) statuses)
    (pi/client:stop! chat)))
