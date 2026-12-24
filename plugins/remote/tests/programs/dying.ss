#!tuna
;; Has a program there, and dies as that ends.
(import (tuna) (test-runner) (hooks) (runs) (processes) (remote-test) (processes-test family))

(hooks:add! runs:ended (lambda (b end) (remote-test:kill-self!)))

(runs:start "*other*" (cadr (processes-test/family:staying (string-append remote-test:box "/pids")))
  (processes:options [directory (string-append "/ssh:box:" remote-test:box "/")]))

(test-runner:wait-until (lambda () #f))
