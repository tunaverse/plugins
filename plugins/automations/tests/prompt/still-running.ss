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
    ;; An entry told as one of the session's before is none of a reply said after.
    (test-runner:wait-until (lambda () (and (not (pi/client:chat-restoring? chat)) (test-pi:last-request (test-pi:fake (pi/client:chat-process chat)) "get_entries"))))
    (test-pi:append-entry! (test-pi:fake (pi/client:chat-process chat)) (test-pi:entry "a1" #f message))
    ;; Pi is asked for its state as a turn ends.
    (test-pi:set-state! (test-pi:fake (pi/client:chat-process chat)) '(("isStreaming" . #f)))
    (test-pi:say! (test-pi:fake (pi/client:chat-process chat))
      (test-pi:event "message_start" (cons "message" message))
      (test-pi:event "message_end" (cons "message" message))
      (test-pi:event "agent_settled"))
    (test-runner:wait-for-value '(finished) statuses)
    (test-runner:wait-until (lambda () (null? (pi/client:chats))))))
