#!tuna
(plugin (modes-test bad minor-malformed))
(import (modes) (modes-test text))

(modes:define-minor-mode bad "Bad." (lighter))
