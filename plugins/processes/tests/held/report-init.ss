#!tuna
(import (tuna) (processes))
(advice-add! report (lambda (next c) (next c) (putprop 'processes-test 'reported #t)))
