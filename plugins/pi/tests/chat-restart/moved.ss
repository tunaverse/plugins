#!tuna
(import (test) (test-user) (test-runner) (pi client) (chat) (chat source) (chat conversation) (chat tree) (pi) (test-pi) (pi-test chat) (pi-test edits))

(pi-test/edits:save!)

(define (widths chat) (map chat/source:picture-width (chat/conversation:prompt-pictures (chat/conversation:buffer chat))))

(test "the message is in the prompt with its edit, the chat does not claim to know its outcome, and the tree has its rows"
  (test-runner:wait-until (lambda () (pair? (pi/client:chats))))
  (let ([chat (car (pi/client:chats))])
    (pi-test/chat:idle chat)
    (test-runner:wait-until (lambda () (equal? "And then more" (pi-test/chat:prompt-text chat))) (lambda () (pi-test/chat:prompt-text chat)))
    (test-user:settle)
    (check (chat/tree:showing? chat))
    (test-runner:wait-until (lambda () (= 5 (length (pi-test/chat:texts "ui-tree-row")))) (lambda () (pi-test/chat:texts "ui-tree-row")))
    (test-user:press! "C-x o")
    (check-equal? '(("This may not have been sent; look before you send it again.") ("Editing what you said Back"))
      (list (pi-test/chat:texts "chat-notice") (pi-test/chat:texts "chat-place")))
    (check-equal? '(30) (widths chat))
    (test-user:press! "C-c C-b")
    (check-equal? '("a draft" (20 30)) (list (pi-test/chat:prompt-text chat) (widths chat)))
    (test-runner:wait-until (lambda () (= 2 (length (pi-test/chat:elements "rich-text-image")))) (lambda () (pi-test/chat:texts "chat-attachment")))))
