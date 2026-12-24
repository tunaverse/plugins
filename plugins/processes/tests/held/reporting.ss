#!tuna
(import (tuna) (test-runner))

(test-runner:wait-until (lambda () (getprop 'processes-test 'reported #f)))
