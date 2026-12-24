#!tuna
(plugin (commands-test string-name))
(import (commands))

(commands:define-command ("f") "A string name." 1)
