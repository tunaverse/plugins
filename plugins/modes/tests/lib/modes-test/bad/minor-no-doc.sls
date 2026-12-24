#!tuna
(plugin (modes-test bad minor-no-doc))
(import (modes) (modes-test text))

(modes:define-minor-mode bad (lighter "Bad"))
