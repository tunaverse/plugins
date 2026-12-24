#!tuna
(import (tuna) (test-runner) (processes) (pi client) (test-pi) (pi-test) (pi-test reopening) (processes-test holding))

(define chat (pi-test:started (getenv "HOME") "kept-session"))
(define f (pi-test:fake chat))

(test-pi:answer! f "prompt" (lambda (r) '(("disposition" . "queued"))))
(pi-test:outcome (pi-test:in-task (lambda () (pi/client:send! chat "look at this" '() '("look at this" . picture)))))
(test-pi:say! f (test-pi:event "queue_update" '("steering" . #("look at this")) '("followUp" . #())))
(test-pi:hold! f "bash")
(pi/client:run-shell! chat "make test" #f)
(test-pi:take-held! f "bash")
(test-runner:wait-until (lambda () (equal? '(("make test" . #f)) (map (lambda (e) (vector-ref e 8)) (pi-test/reopening:saved-chats)))) pi-test/reopening:saved-chats)
(processes-test/holding:keep! "holder-pid" (processes-test/holding:parent (processes:pid (pi/client:chat-process chat))))
