#!tuna
(import (tuna) (test) (test-runner) (buffers) (runs) (processes) (remote-test) (processes-test family))

(define b
  (runs:start "*other*" (cadr (processes-test/family:staying (string-append remote-test:box "/pids")))
    (processes:options [directory (string-append "/ssh:box:" remote-test:box "/")])))

(test "a build that another Tuna ends ends by a signal here"
  (test-runner:wait-until (lambda () (runs:status b)))
  (check-equal? -1 (runs:status b)))
