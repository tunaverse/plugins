#!tuna
(plugin (modes-test bad minor-twice))
(import (modes) (modes-test text))

(modes:define-minor-mode bad "Bad." (lighter "Bad") (lighter "Worse"))
