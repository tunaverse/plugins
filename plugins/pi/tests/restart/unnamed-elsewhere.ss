#!tuna
(import (tuna) (test) (test-runner) (pi client) (pi-test) (pi-test reopening) (processes-test holding))

(test "a chat started on a session whose Pi another Tuna has, which no saved chat names, starts no second Pi"
  (check-equal? '() (pi/client:chats))
  (let ([chat (pi/client:start (getenv "HOME") "kept-session")])
    (check-equal? '(#f exited) (list (pi/client:chat-process chat) (pi/client:chat-activity chat)))
    (check-equal? (list (list 'notice 'error pi-test/reopening:unreachable)) (pi-test:transcript chat))
    (check-equal? (list (processes-test/holding:kept "pi-pid")) (pi-test/reopening:started-pids (getenv "HOME")))))
