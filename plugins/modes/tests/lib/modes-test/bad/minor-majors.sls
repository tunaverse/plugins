#!tuna
(plugin (modes-test bad minor-majors))
(import (modes) (modes-test text))

(modes:define-minor-mode bad "Bad." (majors "text"))
