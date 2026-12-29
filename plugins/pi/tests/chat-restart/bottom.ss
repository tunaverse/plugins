#!tuna
(import (tuna) (test-user) (test-runner) (views) (layout) (chat) (chat conversation) (pi) (pi-test chat) (pi-test long))

(pi-test/long:save! "shown-session" "Shown")
(pi-test/long:save! "left-session" "Left")

(define shown (pi-test/chat:started (getenv "HOME") "shown-session"))
(define left (pi-test/chat:started (getenv "HOME") "left-session"))

(chat/conversation:show! left)
(test-user:settle)
(chat/conversation:show! shown)
(test-runner:wait-until (lambda () (pair? (pi-test/chat:texts "chat-reply"))))
(test-user:settle)
