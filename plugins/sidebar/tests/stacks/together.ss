#!tuna
(import (test) (sidebar) (layout) (layout-split) (buffers) (document) (timers) (sidebar-test panels))

(define files sidebar-test/panels:files)
(define outline sidebar-test/panels:outline)
(define panels sidebar-test/panels:panels)
(define view sidebar-test/panels:view)

(sidebar:add! "Explorer" 'files files outline)
(timers:sleep 0)

(test "one item of both buffers takes the two tabs' place"
  (check-equal? '(("Explorer" files ("Files" "Symbols"))) (panels)))

(test "the user makes one view larger and collapses the other"
  (layout:select! (view (outline)))
  (layout:select! (view (files)))
  (layout:set-part-attribute! (layout:view-node (view (files))) 'weight 3)
  (layout:select! (view (outline)))
  (layout-split:toggle-collapsed)
  (timers:sleep 0)
  (call-with-output-file (string-append (getenv "HOME") "/expected.ss")
    (lambda (p) (write (car (document:datums (buffers:document layout:buffer))) p))))
