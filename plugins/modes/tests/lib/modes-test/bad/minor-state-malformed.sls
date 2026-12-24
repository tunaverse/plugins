#!tuna
(plugin (modes-test bad minor-state-malformed))
(import (modes) (modes-test text))

(modes:define-minor-mode bad "Bad." (state x))
