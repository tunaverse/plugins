#!tuna
(import (tuna) (test-runner) (processes) (pi client) (test-pi) (pi-test) (processes-test holding))

(define chat (pi-test:started (getenv "HOME") "read-session" (pi/client:access read-only)))

(test-pi:say! (pi-test:fake chat) (test-pi:event "agent_start")
  (test-pi:event "message_start" (cons "message" (test-pi:user-message "make a file"))))
(test-runner:wait-until (lambda () (pi/client:chat-working? chat)))
(call-with-output-file "pi-pid" (lambda (p) (write (processes:pid (pi/client:chat-process chat)) p)))
(processes-test/holding:keep! "holder-pid" (processes-test/holding:parent (processes:pid (pi/client:chat-process chat))))
