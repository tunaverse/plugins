#!tuna
(import (terminal-agents-test restarting) (processes-test holding))

(terminal-agents-test/restarting:start!)
(terminal-agents-test/restarting:note-pids!)
(processes-test/holding:kill-self!)
