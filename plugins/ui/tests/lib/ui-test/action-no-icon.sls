#!tuna
(plugin (ui-test action-no-icon))
(import (commands) (ui))

(commands:define-command (nothing) "Does nothing." (void))
(ui:define-action nothing-action (title "Nothing") (command nothing))
