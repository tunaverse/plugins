#!tuna
(import (test) (test-user) (sidebar) (layout) (layout-split) (timers) (sidebar-test panels))

(define files sidebar-test/panels:files)
(define outline sidebar-test/panels:outline)
(define notes sidebar-test/panels:notes)
(define panels sidebar-test/panels:panels)
(define view sidebar-test/panels:view)

(sidebar:add! "Explorer" 'files files notes outline)
(timers:sleep 0)

(test "a view the user moved to a tab of its own stays there"
  (check-equal? '(("Explorer" files ("Files" "Notes")) (#f #f ("Symbols"))) (panels)))

(test "the user moves it back, collapses it and makes another view larger"
  (layout:select! (view (outline)))
  (test-user:press! "C-x w w K RET")
  (check-equal? '(("Explorer" files ("Files" "Notes" "Symbols"))) (panels))
  (layout-split:toggle-collapsed)
  (layout:set-part-attribute! (layout:view-node (view (files))) 'weight 3)
  (timers:sleep 0))
