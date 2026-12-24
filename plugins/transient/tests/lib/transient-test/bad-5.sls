#!tuna
(plugin (transient-test bad-5))
(import (transient) (options))
(transient:define-menu m "Doc." (incompatible "--a"))
