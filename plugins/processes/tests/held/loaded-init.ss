#!tuna
(import (tuna) (processes) (processes-test holding))
(advice-add! report (lambda (next c) (next c) (putprop 'processes-test 'reported #t)))
