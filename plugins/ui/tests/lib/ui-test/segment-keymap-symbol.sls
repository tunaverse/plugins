#!tuna
(plugin (ui-test segment-keymap-symbol))
(import (ui))

(define (show-a view) "a")

(ui:define-segment bad (show show-a) (keymap 'keys))
