(import (tuna) (test) (pi) (pi-test reopening) (processes-test holding))

(test "a chat stopped before it has its Pi back still ends it"
  (let ([chat (car (pi:chats))])
    (check-equal? #f (pi:chat-process chat))
    (pi:stop! chat)
    (pi-test/reopening:signal-holder! (getenv "HOME") "-CONT")
    (check (processes-test/holding:ended-within? (list (processes-test/holding:kept "pi-pid")) 15))))
