#!tuna
(import (tuna) (hooks) (processes) (runs) (remote-test))

(hooks:add! runs:ended (lambda (b end) (spawn-task (lambda (restore) (exit 0)))))
(runs:start "*short*" "echo short" (processes:options [directory (string-append "/ssh:box:" remote-test:box "/")]))
(suspend (lambda (resume) (void)))
