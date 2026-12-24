#!tuna
(import (tuna) (test-runner))

(test-runner:wait-until (lambda () (getprop 'runs-test 'reported #f)))
