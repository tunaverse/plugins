#!tuna
(import (tuna) (test-runner) (processes-test restoring))

(test-runner:wait-until processes-test/restoring:restoring?)
(processes-test/restoring:fail!)
(test-runner:wait-until (lambda () (= 2 (length (getprop 'processes-test 'events)))))
