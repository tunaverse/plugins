#!tuna
(import (tuna) (test-runner) (timers) (processes) (runs) (remote-test) (processes-test family))

(define pids-file (string-append (getenv "HOME") "/pids"))
(define b
  (runs:start "*build*" (cadr (processes-test/family:staying pids-file)) (processes:options [directory (string-append "/ssh:box:" remote-test:box "/")])))
(processes-test/family:wait-for-pids pids-file)
(test-runner:wait-until (lambda () (exists processes:pid (filter processes:held? (processes:all)))))
(remote-test:signal-line! "-STOP")
(runs:stop b)
