#!tuna
(plugin (ui-test segment-show-twice))
(import (ui))

(define (show-a view) "a")

(ui:define-segment bad (show show-a) (show show-a))
