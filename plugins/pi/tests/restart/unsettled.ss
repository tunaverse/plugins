(import (tuna) (test) (test-runner) (pi) (pi-test) (pi-test reopening) (processes-test holding))

(test "a Pi taken back that has yet to answer may be at work, so it is not ended for a restart"
  (let ([chat (car (pi:chats))])
    (test-runner:wait-until (lambda () (pi:chat-process chat)))
    (check-equal? 'starting (pi:chat-activity chat))
    (check-equal? '(refused "Pi has yet to say whether it works; two Pis on one session would each write their own tree")
      (pi-test:refusal (lambda () (pi:restart! chat))))
    (check-equal? (processes-test/holding:kept "pi-pid") (pi-test/reopening:pid-of chat))))
