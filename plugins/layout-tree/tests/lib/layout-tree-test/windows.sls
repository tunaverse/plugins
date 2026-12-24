#!tuna
(plugin (layout-tree-test windows))
(import (buffers) (options) (layout-tree))

;; Made as a configuration makes it, before a saved layout is drawn.
(define tree (layout-tree:buffer "Windows"))

(buffers:with-buffer tree (options:set-local! layout-tree:root layout-tree:windows))
