#!tuna
(plugin (commands-test number-parameter))
(import (commands))

(commands:define-command (f 1) "A number." 1)
