#!tuna
(plugin (buffers-test kind-draw-symbol))
(import (buffers))

(buffers:define-kind bad (draw 'not-a-procedure))
