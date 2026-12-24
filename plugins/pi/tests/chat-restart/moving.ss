#!tuna
(import (test-user) (test-runner) (chat) (chat conversation) (chat looking) (chat moves) (chat tree) (pi) (test-pi) (chat-test pictures) (pi-test chat) (pi-test edits))

(pi-test/edits:save!)

(define chat (pi-test/chat:started (getenv "HOME") "edited-session"))

(chat/conversation:show! chat)
(test-runner:wait-until (lambda () (chat/looking:tree chat)))
(test-user:settle)
(test-user:type! "a draft")
(chat-test/pictures:paste! "draft.png" "image/png" (chat-test/pictures:png 20 10 100))
(pi-test/chat:at! chat "And then")
(test-user:press! "e")
(test-runner:wait-until (lambda () (chat/looking:look-of chat)))
(test-user:settle)
(test-user:type! " more")
(chat-test/pictures:paste! "edit.png" "image/png" (chat-test/pictures:png 30 10 100))
(test-pi:hold! (pi-test/chat:fake chat) "prompt")
(test-user:press! "RET")
(test-runner:wait-until (lambda () (chat/moves:under-way? chat)))
(test-user:press! "C-c C-t")
(test-runner:wait-until (lambda () (chat/tree:showing? chat)))
(test-user:settle)
