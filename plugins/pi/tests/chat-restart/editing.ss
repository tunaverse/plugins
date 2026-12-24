#!tuna
(import (test-user) (test-runner) (chat) (chat conversation) (chat looking) (pi) (test-pi) (pi-test chat) (pi-test edits))

(pi-test/edits:save!)

(define chat (pi-test/chat:started (getenv "HOME") "edited-session"))

(chat/conversation:show! chat)
(test-runner:wait-until (lambda () (chat/looking:tree chat)))
(test-user:settle)
(test-user:type! "a draft")
(pi-test/chat:at! chat "And then")
(test-user:press! "e")
(test-runner:wait-until (lambda () (chat/looking:look-of chat)))
(test-user:settle)
(test-user:type! " more")
