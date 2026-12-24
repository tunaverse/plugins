#!tuna
(import (test) (sidebar) (buffers) (timers) (sidebar-test panels))

(define outline sidebar-test/panels:outline)
(define notes sidebar-test/panels:notes)
(define sections sidebar-test/panels:sections)
(define attribute sidebar-test/panels:attribute)

(buffers:make "*scratch*" "")

(sidebar:add! "Explorer" 'files outline notes)
(timers:sleep 0)

(test "a section that lost its first views keeps its header and stays closed, and a section the item lost is gone"
  (check-equal? '((collapsed "Symbols") ("Notes")) (sections "Explorer"))
  (check-equal? '(#f 5) (map (lambda (key) (attribute (outline) key)) '(size weight)))
  (timers:sleep 0))
