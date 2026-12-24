#!tuna
(plugin (ui-test segment-show-number))
(import (ui))

(define (show-a view) "a")

(ui:define-segment bad (show 3))
