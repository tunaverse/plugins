#!tuna
(plugin (transient-test bad-8))
(import (transient) (options))
(transient:define-menu m "Doc." (incompatible ("--a" 2)))
