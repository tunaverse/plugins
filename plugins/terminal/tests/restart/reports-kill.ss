#!tuna
(import (terminal-test told) (processes-test holding))

(terminal-test/told:start! "kill")
(processes-test/holding:kill-self!)
