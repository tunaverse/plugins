#!tuna
(import (tuna) (test-runner) (buffers) (scratch) (undo-log-test steps))

(test-runner:wait-until (lambda () (buffers:find "*scratch*")))
(undo-log-test/steps:write-session! (buffers:find "*scratch*") "next")
