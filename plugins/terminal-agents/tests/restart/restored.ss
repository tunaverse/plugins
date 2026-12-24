#!tuna
(import (tuna) (test) (terminal-agents-test restarting))

(test "every agent is as it was, only what changed meanwhile is news, and one stopped before comes back with fg"
  (terminal-agents-test/restarting:check-restored!))
