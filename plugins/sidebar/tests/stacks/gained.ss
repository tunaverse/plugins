#!tuna
(import (test) (test-user) (sidebar) (layout) (timers) (sidebar-test panels))

(define files sidebar-test/panels:files)
(define outline sidebar-test/panels:outline)
(define notes sidebar-test/panels:notes)
(define panels sidebar-test/panels:panels)
(define view sidebar-test/panels:view)
(define attribute sidebar-test/panels:attribute)

(sidebar:add! "Explorer" 'files files notes outline)
(timers:sleep 0)

(test "a buffer the item gained shows at its place, the others' sizes and what was collapsed as they were"
  (check-equal? '(("Explorer" files ("Files" "Notes" ("Symbols")))) (panels))
  (check-equal? 3 (attribute (files) 'weight)))

(test "the user closes all but one view with C-x 0, and the panel keeps its title and icon"
  (layout:select! (view (notes)))
  (test-user:press! "C-x 0")
  (check-equal? '(("Explorer" files ("Files" ("Symbols")))) (panels))
  (layout:select! (view (files)))
  (test-user:press! "C-x 0")
  (check-equal? '(("Explorer" files ("Symbols"))) (panels))
  (timers:sleep 0))
