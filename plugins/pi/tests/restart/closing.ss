#!tuna
(import (tuna) (test) (pi client) (pi-test reopening) (processes-test holding))

(test "a chat stopped before it has its Pi back still ends it"
  (let ([chat (car (pi/client:chats))])
    (check-equal? #f (pi/client:chat-process chat))
    (pi/client:stop! chat)
    (pi-test/reopening:signal-holder! (getenv "HOME") "-CONT")
    (check (processes-test/holding:ended-within? (list (processes-test/holding:kept "pi-pid")) 15))))
