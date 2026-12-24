#!tuna
(import (tuna) (test-runner) (timers) (pi client))

(test-runner:wait-until (lambda () (and (pair? (pi/client:chats)) (pi/client:chat-process (car (pi/client:chats))))))
(call-with-output-file "attached" (lambda (p) (write #t p)))
(timers:sleep 100)
