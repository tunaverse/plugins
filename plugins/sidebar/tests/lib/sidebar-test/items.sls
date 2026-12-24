#!tuna
(plugin (sidebar-test items))
(import (buffers) (layout-tree) (sidebar))

(define (notes) (or (buffers:find " *Notes*") (buffers:make " *Notes*" "notes\n")))

(sidebar:add! "Layout" 'layout layout-tree:buffer)
(sidebar:add! "Notes" 'notebook notes)
