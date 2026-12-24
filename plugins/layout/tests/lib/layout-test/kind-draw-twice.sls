#!tuna
(plugin (layout-test kind-draw-twice))
(import (layout))

(layout:define-container plain (draw car) (draw cdr))
