#!tuna
(import (tuna) (test-user) (test-runner) (views) (layout) (layout-split) (buffers) (chat) (chat conversation) (pi client) (pi) (pi-test chat) (pi-test long))

(pi-test/long:save! "first-session" "First")
(pi-test/long:save! "second-session" "Second")

(define first (pi-test/chat:started (getenv "HOME") "first-session"))
(define second (pi-test/chat:started (getenv "HOME") "second-session"))

(chat/conversation:show! first)
(test-user:type! "first draft")
(layout-split:split-view! (layout:selected-view) (layout-split:direction row))
(chat/conversation:show! second)
(test-runner:wait-until (lambda () (= 2 (length (pi-test/chat:texts "chat-prompt")))))
(test-user:settle)

(call-with-output-file "windows"
  (lambda (p)
    (write (map (lambda (v) (cons (views:id v) (pi/client:chat-session-id (chat/conversation:conversation-of (views:buffer v)))))
             (remp (lambda (v) (buffers:internal-name? (buffers:name (views:buffer v)))) (layout:views)))
      p))
  'replace)
