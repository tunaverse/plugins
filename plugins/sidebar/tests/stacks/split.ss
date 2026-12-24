#!tuna
(import (test) (sidebar) (timers) (sidebar-test panels))

(define files sidebar-test/panels:files)
(define outline sidebar-test/panels:outline)
(define notes sidebar-test/panels:notes)
(define panels sidebar-test/panels:panels)
(define attribute sidebar-test/panels:attribute)

(sidebar:add! "Notes" 'notebook notes)
(sidebar:add! "Explorer" 'files files outline)
(timers:sleep 0)

(test "an item registered before the stack's takes one of its buffers, and the stack stays with the item of its title, sizes and what was collapsed as they were"
  (check-equal? '(("Explorer" files ("Files" ("Symbols"))) ("Notes" notebook ("Notes"))) (panels))
  (check-equal? 3 (attribute (files) 'weight))
  (timers:sleep 0))
