#!tuna
(import (tuna) (plugins))
(advice-add! report (lambda (next c) (next c) (putprop 'runs-test 'reported #t)))
;; Saved data is filed by its plugin's source, so this Tuna, as one that
;; loads another copy of the plugins, knows of no run.
(advice-add! plugins:module-source (lambda (next name) "/elsewhere"))
(import (runs))
