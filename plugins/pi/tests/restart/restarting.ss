#!tuna
(import (tuna) (pi client) (pi-test) (pi-test reopening))

(define chat (pi-test:started (getenv "HOME") "kept-session"))
(pi-test/reopening:unanswered-restart chat)
