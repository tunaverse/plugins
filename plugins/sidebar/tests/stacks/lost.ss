#!tuna
(import (test) (sidebar) (buffers) (timers) (sidebar-test panels))

(define files sidebar-test/panels:files)
(define outline sidebar-test/panels:outline)
(define panels sidebar-test/panels:panels)
(define attribute sidebar-test/panels:attribute)

(sidebar:add! "Explorer" 'files files outline)
(timers:sleep 0)

(test "the view of a buffer the item lost is gone, the others as they were"
  (check-equal? '(("Explorer" files ("Files" ("Symbols")))) (panels))
  (check-equal? 3 (attribute (files) 'weight))
  (check-equal? #f (buffers:find " *Notes*"))
  (timers:sleep 0))
