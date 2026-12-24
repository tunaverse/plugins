#!tuna
(plugin (ui-test segment-unknown-clause))
(import (ui))

(define (show-a view) "a")

(ui:define-segment bad (show show-a) (draw show-a))
