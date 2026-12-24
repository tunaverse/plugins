#!tuna
(import (test-user) (chat) (chat conversation) (pi) (test-pi) (pi-test chat))

(chat/conversation:show! (pi-test/chat:started (getenv "HOME") "kept-session"))
(test-user:type! "unsent words")
