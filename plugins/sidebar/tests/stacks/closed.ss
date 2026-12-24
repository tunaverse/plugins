#!tuna
(import (test) (test-user) (sidebar) (layout) (timers) (sidebar-test panels))

(define files sidebar-test/panels:files)
(define outline sidebar-test/panels:outline)
(define notes sidebar-test/panels:notes)
(define panels sidebar-test/panels:panels)
(define view sidebar-test/panels:view)

(sidebar:add! "Explorer" 'files files notes outline)
(timers:sleep 0)

(test "the views the user closed are back at their places"
  (check-equal? '(("Explorer" files ("Files" "Notes" "Symbols"))) (panels)))

(test "the user moves one view out of the stack, to a tab of its own"
  (layout:select! (view (outline)))
  (test-user:press! "C-x w w I RET")
  (check-equal? '(("Explorer" files ("Files" "Notes")) (#f #f ("Symbols"))) (panels))
  (timers:sleep 0))
