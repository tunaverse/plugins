#!tuna
(import (tuna) (test-user) (test-runner) (processes) (pi client) (pi) (test-pi) (pi-test chat) (pi-test turns) (pi-test kept)
        (processes-test holding))

(define chats (map (lambda (session) (pi-test/chat:started (getenv "HOME") session)) '("lost" "ended" "resting")))

(define (pid-of chat) (processes:pid (pi/client:chat-process chat)))

(test-user:settle)
(for-each (lambda (chat) (pi-test/turns:starts! (pi-test/chat:fake chat))) (list (car chats) (cadr chats)))
(for-each (lambda (chat) (pi-test/turns:wait-for-state '(working "Working") chat)) (list (car chats) (cadr chats)))
(processes-test/holding:keep! "pids" (append (map (lambda (chat) (processes-test/holding:parent (pid-of chat))) chats) (map pid-of chats)))
(pi-test/kept:wait-until-saved! "resting")
(processes-test/holding:kill-self!)
