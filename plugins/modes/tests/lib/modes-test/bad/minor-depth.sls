#!tuna
(plugin (modes-test bad minor-depth))
(import (modes) (modes-test text))

(modes:define-minor-mode bad "Bad." (depth 'high))
