#!tuna
(import (commands) (ui))

(commands:define-command (nothing) "Does nothing." (void))
(ui:define-action nothing-action (title 'nothing) (icon 'add "+") (command nothing))
