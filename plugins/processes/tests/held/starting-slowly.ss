#!tuna
(import (tuna) (test-runner) (processes) (processes-test holding))

(processes-test/holding:slow-holders! 3)
(define p (processes-test/holding:start (processes-test/holding:make-recorder) '("sleep" "600") 'wait))
(test-runner:wait-until (lambda () (processes-test/holding:starting? (processes:id p))))
(processes-test/holding:keep! "started-program" (processes:id p))
(processes-test/holding:kill-self!)
