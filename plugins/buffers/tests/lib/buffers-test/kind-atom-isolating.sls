#!tuna
(plugin (buffers-test kind-atom-isolating))
(import (buffers))

(buffers:define-kind bad (content atom) (isolating))
