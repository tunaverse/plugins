#!tuna
(import (tuna) (test-user) (test-runner) (views) (buffers) (layout) (chat) (chat conversation) (pi) (pi-test chat) (pi-test long) (pi-test place) (views-test page))

(pi-test/long:save! "long-session" "Long")

(define chat (pi-test/chat:started (getenv "HOME") "long-session"))

(chat/conversation:show! chat)
(test-runner:wait-until (lambda () (pair? (pi-test/chat:texts "chat-reply"))))
(test-user:settle)
(test-user:type! "unsent words")

(define v (layout:selected-view))

(views-test/page:report! (views-test/page:open 200) v (pi-test/place:line-of v "Long question 5") 0 #t)

(call-with-output-file "left" (lambda (p) (write (pi-test/place:top v) p)) 'replace)
