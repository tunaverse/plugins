#!tuna
(import (saved) (test-runner) (processes) (terminal) (terminal-test) (terminal-test told) (processes-test holding))

(define shell (terminal:start #f))
(terminal-test:wait-for shell "$ ")
(terminal:send! shell "sleep 600\r")
(test-runner:wait-for-value "sleep 600" (lambda () (terminal:command shell)))
(define program (terminal:start '("sleep" "601")))
(test-runner:wait-until (lambda () (processes:pid (terminal:process program))))
(terminal-test/told:wait-for-entries! 2)
;; As a crash before the terminals' entries reached the disk leaves it.
(delete-file (string-append (getenv "HOME") "/.local/share/tuna/saved/" (saved:relative-file '(terminal) '%terminals)))
(processes-test/holding:kill-self!)
