#!tuna
(import (tuna) (test-runner) (automations) (automations prompt) (pi) (processes) (pi client) (test-pi) (processes-test holding))

(define id (automations:add! "job" "in 30 minutes" (list 'prompt "make a file" (getenv "HOME") '(agent pi))))

(automations:run-now! id)
(test-runner:wait-until (lambda () (pair? (pi/client:chats))))

(define chat (car (pi/client:chats)))

;; Unanswered, so Tuna ends while the run has yet to send its prompt.
(test-runner:wait-until (lambda () (test-pi:last-request (test-pi:fake (pi/client:chat-process chat)) "set_session_name")))
(processes-test/holding:keep! "holder-pid" (processes-test/holding:parent (processes:pid (pi/client:chat-process chat))))
