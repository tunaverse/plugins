#!tuna
(import (tuna) (processes) (processes-test holding))
(advice-add! report (lambda (next c) (next c) (putprop 'processes-test 'reported #t)))
(call-as-owner '(processes-test holding) (lambda () (spawn-task (lambda (restore) (processes:held)))))
