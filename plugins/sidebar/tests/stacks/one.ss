#!tuna
(import (test) (test-user) (sidebar) (layout) (timers) (sidebar-test panels))

(define outline sidebar-test/panels:outline)
(define notes sidebar-test/panels:notes)
(define panels sidebar-test/panels:panels)
(define view sidebar-test/panels:view)

(sidebar:add! "Explorer" 'files outline)
(sidebar:add! "Notes" 'notebook notes)
(timers:sleep 0)

(test "an item left with one buffer shows it alone, and a buffer another item took gets that item's tab"
  (check-equal? '(("Explorer" files ("Symbols")) ("Notes" notebook ("Notes"))) (panels))
  (layout:select! (view (outline)))
  (test-user:settle)
  (check-equal? '() (test-user:elements (test-user:screen) "split-header")))
