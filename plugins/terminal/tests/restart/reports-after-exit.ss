#!tuna
(import (tuna) (test) (terminal-test told))

(test "after a restart every terminal has the reports, title and command it had, with their times, and a report made meanwhile"
  (terminal-test/told:check-restored!))
