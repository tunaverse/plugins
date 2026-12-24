#!tuna
(import (tuna) (test-runner) (pi client) (pi-test reopening) (processes-test holding))

;; The new chat's start saves every chat, the one with no Pi yet too.
(define new (pi/client:start (getenv "HOME")))
(test-runner:wait-until (lambda () (pi-test/reopening:saved-held-id (pi/client:chat-session-id new))))
(when (pi/client:chat-process (pi-test/reopening:chat-on "kept-session")) (error 'leaving-killed "the chat has reopened"))
(processes-test/holding:kill-self!)
