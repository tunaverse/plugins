#!tuna
(import (test) (sidebar) (timers) (sidebar-test panels))

(define files sidebar-test/panels:files)
(define outline sidebar-test/panels:outline)
(define notes sidebar-test/panels:notes)
(define panels sidebar-test/panels:panels)
(define attribute sidebar-test/panels:attribute)

(sidebar:add! "Explorer" 'files files notes outline)
(timers:sleep 0)

(test "one item has every buffer, sizes and what was collapsed as they were"
  (check-equal? '(("Explorer" files ("Files" "Notes" ("Symbols")))) (panels))
  (check-equal? 3 (attribute (files) 'weight))
  (timers:sleep 0))
