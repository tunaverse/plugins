#!tuna
(import (tuna) (test-runner) (automations) (automations prompt) (pi) (processes) (pi client) (test-pi) (processes-test holding))

;; Two runs far enough off that only run-now! starts them.
(define id (automations:add! "job" "in 30 minutes" (list 'prompt "make a file" (getenv "HOME") '(agent pi))))

(automations:run-now! id)
(test-runner:wait-until (lambda () (pair? (pi/client:chats))))

(define chat (car (pi/client:chats)))

(test-runner:wait-until (lambda () (test-pi:last-request (test-pi:fake (pi/client:chat-process chat)) "prompt")))
(test-pi:say! (test-pi:fake (pi/client:chat-process chat)) (test-pi:event "agent_start")
  (test-pi:event "message_start" (cons "message" (test-pi:user-message "make a file"))))
(test-runner:wait-until (lambda () (pi/client:chat-working? chat)))
(call-with-output-file "pi-pid" (lambda (p) (write (processes:pid (pi/client:chat-process chat)) p)))
(processes-test/holding:keep! "holder-pid" (processes-test/holding:parent (processes:pid (pi/client:chat-process chat))))
