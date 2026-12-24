#!tuna
(plugin (commands-test no-expression))
(import (commands))

(commands:define-command (f [x]) "No expression." x)
