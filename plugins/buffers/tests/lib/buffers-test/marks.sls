#!tuna
(plugin (buffers-test marks))
(import (buffers))

(buffers:define-layer marks (sticky both) (evaporate) (keymap 'mark-keys))
