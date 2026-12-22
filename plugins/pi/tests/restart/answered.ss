(import (tuna) (test) (pi) (pi-test) (pi-test reopening))

(test "the chat has its Pi back and no question"
  (let ([chat (pi-test/reopening:chat-on "kept-session")])
    (pi-test:idle chat)
    (check-equal? '() (pi:chat-dialogs chat))
    (pi:stop! chat)))
