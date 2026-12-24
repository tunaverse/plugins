#!tuna
(import (tuna) (test) (test-runner) (commands) (processes) (pi client) (pi-test reopening) (processes-test holding))

(test "stop-unclaimed ends no program a plugin asked for but could not reach"
  (let ([chat (car (pi/client:chats))])
    (test-runner:wait-until (lambda () (eq? 'exited (pi/client:chat-activity chat))))
    (pi-test/reopening:signal-holder! (getenv "HOME") "-CONT")
    (commands:run processes:stop-unclaimed)
    (check (not (processes-test/holding:ended-within? (list (processes-test/holding:kept "pi-pid")) 2)))
    (pi/client:restart! chat)
    (check-equal? (processes-test/holding:kept "pi-pid") (pi-test/reopening:pid-of chat))))
