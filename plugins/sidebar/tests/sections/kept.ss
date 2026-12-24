#!tuna
(import (test) (sidebar) (layout) (buffers) (timers) (sidebar-test panels))

(define files sidebar-test/panels:files)
(define outline sidebar-test/panels:outline)
(define notes sidebar-test/panels:notes)
(define sections sidebar-test/panels:sections)
(define view sidebar-test/panels:view)
(define attribute sidebar-test/panels:attribute)

(buffers:make "*scratch*" "")

(sidebar:add! "Explorer" 'files (list files outline) (sidebar:collapsed notes))
(timers:sleep 0)

(test "a restart keeps what the user opened and closed"
  (check-equal? '((collapsed "Files" "Symbols") ("Notes")) (sections "Explorer"))
  (check-equal? '(content #f) (map (lambda (b) (attribute (b) 'size)) (list files outline)))
  (layout:set-part-attribute! (layout:view-node (view (outline))) 'weight 5)
  (timers:sleep 0))
