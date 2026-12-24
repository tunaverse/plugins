#!tuna
(plugin (modes-test bad minor-unknown))
(import (modes) (modes-test text))

(modes:define-minor-mode bad "Bad." (colour "red"))
