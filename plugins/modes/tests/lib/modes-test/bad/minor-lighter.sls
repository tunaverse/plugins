#!tuna
(plugin (modes-test bad minor-lighter))
(import (modes) (modes-test text))

(modes:define-minor-mode bad "Bad." (lighter 'bad))
