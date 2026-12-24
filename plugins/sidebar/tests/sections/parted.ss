#!tuna
(import (test) (sidebar) (buffers) (timers) (sidebar-test panels))

(define outline sidebar-test/panels:outline)
(define notes sidebar-test/panels:notes)
(define sections sidebar-test/panels:sections)
(define attribute sidebar-test/panels:attribute)

(buffers:make "*scratch*" "")

(sidebar:add! "Explorer" 'files outline (sidebar:collapsed notes))
(timers:sleep 0)

(test "a section the configuration parted in two has two headers, both as open as it was, and shares the panel by weight"
  (check-equal? '(("Symbols") ("Notes")) (sections "Explorer"))
  (check-equal? '(#f #f) (map (lambda (b) (attribute (b) 'size)) (list outline notes)))
  (timers:sleep 0))
