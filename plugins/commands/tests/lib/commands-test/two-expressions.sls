#!tuna
(plugin (commands-test two-expressions))
(import (commands))

(commands:define-command (f [x 1 2]) "Two expressions." x)
