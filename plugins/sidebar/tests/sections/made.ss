#!tuna
(import (test) (sidebar) (layout) (layout-split) (buffers) (timers) (sidebar-test panels))

(define files sidebar-test/panels:files)
(define outline sidebar-test/panels:outline)
(define notes sidebar-test/panels:notes)
(define sections sidebar-test/panels:sections)
(define view sidebar-test/panels:view)

(buffers:make "*scratch*" "")

(sidebar:add! "Explorer" 'files (list files outline) (sidebar:collapsed notes))
(timers:sleep 0)

(test "a section and a collapsed one are made, and the user opens the one and closes the other"
  (check-equal? '(("Files" "Symbols") (collapsed "Notes")) (sections "Explorer"))
  (layout:select! (view (outline)))
  (layout-split:toggle-collapsed)
  (layout:select! (view (notes)))
  (check-equal? '((collapsed "Files" "Symbols") ("Notes")) (sections "Explorer"))
  (timers:sleep 0))
