#!tuna
(import (buffers))

(for-each (lambda (name) (buffers:make name (string-append name "\n"))) '("a" "b" "c"))

(import (test) (layout) (layout-tabs) (layout-test parts))

(test "the tab brought forward is in front, and the view selected before the restart is selected"
  (check-equal? '("a" "c") (layout-test/parts:names))
  (check-equal? "a" (layout-test/parts:selected-name)))
