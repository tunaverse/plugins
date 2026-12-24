#!tuna
(import (tuna) (plugins) (processes) (processes-test holding))
(advice-add! report (lambda (next c) (next c) (putprop 'processes-test 'reported #t)))
(advice-add! plugins:module-source (lambda (next name) "/elsewhere"))
(call-as-owner '(processes-test holding) (lambda () (spawn-task (lambda (restore) (processes:held)))))
