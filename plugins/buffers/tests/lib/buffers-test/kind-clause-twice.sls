#!tuna
(plugin (buffers-test kind-clause-twice))
(import (buffers))

(buffers:define-kind bad (content text) (content nodes))
