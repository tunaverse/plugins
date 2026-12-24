#!tuna
(import (test) (sidebar) (buffers) (timers) (sidebar-test panels))

(define outline sidebar-test/panels:outline)
(define notes sidebar-test/panels:notes)
(define sections sidebar-test/panels:sections)
(define attribute sidebar-test/panels:attribute)

(buffers:make "*scratch*" "")

(sidebar:add! "Explorer" 'files (list outline notes))
(timers:sleep 0)

(test "two sections the configuration made one have one header, open as one of them was"
  (check-equal? '(("Symbols" "Notes")) (sections "Explorer"))
  (check-equal? '(content #f) (map (lambda (b) (attribute (b) 'size)) (list outline notes)))
  (timers:sleep 0))
