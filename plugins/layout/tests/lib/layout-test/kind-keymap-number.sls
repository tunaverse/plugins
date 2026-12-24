#!tuna
(plugin (layout-test kind-keymap-number))
(import (layout))

(define keymap-of-nothing 3)

(layout:define-container plain (draw car) (keymap keymap-of-nothing))
