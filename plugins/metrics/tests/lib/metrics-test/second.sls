#!tuna
(plugin (metrics-test second))
(import (metrics))

(metrics:define-metric load (unit count))
