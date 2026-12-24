#!tuna
(plugin (metrics-test first))
(import (metrics))

(metrics:define-metric load (unit ratio) (labels cpu))
