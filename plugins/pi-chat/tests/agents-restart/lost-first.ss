(import (tuna) (test-user) (test-runner) (processes) (pi) (pi-chat) (test-pi) (pi-chat-test) (pi-chat-test turns) (pi-chat-test kept)
        (processes-test holding))

(define chats (map (lambda (session) (pi-chat-test:started (getenv "HOME") session)) '("lost" "ended" "resting")))

(define (pid-of chat) (processes:pid (pi:chat-process chat)))

(test-user:settle)
(for-each (lambda (chat) (pi-chat-test/turns:starts! (pi-chat-test:fake chat))) (list (car chats) (cadr chats)))
(for-each (lambda (chat) (pi-chat-test/turns:wait-for-state '(working "Working") chat)) (list (car chats) (cadr chats)))
(processes-test/holding:keep! "pids" (append (map (lambda (chat) (processes-test/holding:parent (pid-of chat))) chats) (map pid-of chats)))
(pi-chat-test/kept:wait-until-saved! "resting")
(processes-test/holding:kill-self!)
