#!tuna
(plugin (modes-test bad minor-state-default))
(import (modes) (modes-test text))

(modes:define-minor-mode bad "Bad." (state () #t) (default #t))
