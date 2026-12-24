#!tuna
(plugin (commands-test only-string))
(import (commands))

(commands:define-command (f) "Only a string.")
