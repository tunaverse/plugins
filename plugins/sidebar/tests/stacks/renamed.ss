#!tuna
(import (test) (sidebar) (timers) (sidebar-test panels))

(define files sidebar-test/panels:files)
(define outline sidebar-test/panels:outline)
(define notes sidebar-test/panels:notes)
(define panels sidebar-test/panels:panels)
(define attribute sidebar-test/panels:attribute)

(sidebar:add! "Notes" 'notebook notes)
(sidebar:add! "Project" 'folder files outline)
(timers:sleep 0)

(test "a stack whose title no item has goes to the item with the most of its buffers, sizes and what was collapsed as they were"
  (check-equal? '(("Project" folder ("Files" ("Symbols"))) ("Notes" notebook ("Notes"))) (panels))
  (check-equal? 3 (attribute (files) 'weight))
  (timers:sleep 0))
