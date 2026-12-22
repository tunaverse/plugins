(import (tuna) (test) (test-runner) (pi) (pi-test) (pi-test reopening) (processes-test holding))

(test "a chat whose Pi's holder does not answer starts no second Pi, and a restart takes its Pi back once the holder answers"
  (let ([chat (car (pi:chats))] [pid (processes-test/holding:kept "pi-pid")])
    (test-runner:wait-until (lambda () (eq? 'exited (pi:chat-activity chat))))
    (check-equal? (list (list 'notice 'error (pi-test/reopening:unanswered (processes-test/holding:kept "held-id")))) (pi-test:transcript chat))
    (check-equal? '(refused "no Pi was started, as the chat says") (pi-test:refusal (lambda () (pi:restart! chat))))
    (pi-test/reopening:signal-holder! (getenv "HOME") "-CONT")
    (pi:restart! chat)
    (check-equal? pid (pi-test/reopening:pid-of chat))
    (check-equal? '("q2") (map pi:dialog-id (pi:chat-dialogs chat)))
    (check-equal? (list pid) (pi-test/reopening:started-pids (getenv "HOME")))))
