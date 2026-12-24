#!tuna
(plugin (buffers-test kind-text-not-atom))
(import (buffers))

(define (label node) "x")

(buffers:define-kind bad (text label))
