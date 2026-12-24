#!tuna
(import (tuna) (test) (test-runner) (pi client) (pi-test) (pi-test reopening) (processes-test holding))

(test "a chat whose Pi's holder does not answer starts no second Pi, and a restart takes its Pi back once the holder answers"
  (let ([chat (car (pi/client:chats))] [pid (processes-test/holding:kept "pi-pid")])
    (test-runner:wait-until (lambda () (eq? 'exited (pi/client:chat-activity chat))))
    (check-equal? (list (list 'notice 'error (pi-test/reopening:unanswered (processes-test/holding:kept "held-id")))) (pi-test:transcript chat))
    (check-equal? '(refused "no Pi was started, as the chat says") (pi-test:refusal (lambda () (pi/client:restart! chat))))
    (pi-test/reopening:signal-holder! (getenv "HOME") "-CONT")
    (pi/client:restart! chat)
    (check-equal? pid (pi-test/reopening:pid-of chat))
    (check-equal? '("q2") (map pi/client:dialog-id (pi/client:chat-dialogs chat)))
    (check-equal? (list pid) (pi-test/reopening:started-pids (getenv "HOME")))))
