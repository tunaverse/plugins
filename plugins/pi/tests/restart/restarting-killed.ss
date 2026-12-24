#!tuna
(import (tuna) (test-runner) (pi client) (pi-test) (pi-test reopening) (processes-test holding))

(define chat (pi-test:started (getenv "HOME") "kept-session"))
(test-runner:wait-until (lambda () (pi-test/reopening:saved-held-id "kept-session")))
(pi-test/reopening:unanswered-restart chat)
(processes-test/holding:kill-self!)
