(import (tuna) (test) (test-runner) (options) (buffers) (views) (layout) (layout-split) (files) (files-test) (ui) (file-tree) (file-tree-test)
        (file-tree-test sight))

(for-each (lambda (i) (file-tree-test:make! (format "~~/app/many/f~a.txt" i))) (iota 200))
(file-tree-test:make! "~/app/.git/" "~/app/z.txt")

(define user (layout:selected-view))
(views:set-buffer! user (files:visit (files-test:expand "~/app/z.txt")))
(define side (layout-split:split-view! user (layout-split:direction row)))
(file-tree-test/sight:open-page!)
(define tree (file-tree:buffer))
(views:set-buffer! side tree)
(file-tree-test:wait-shown tree '("~/app" "~/app/many" "~/app/z.txt"))
(ui:expand-tree-row! tree (files-test:expand "~/app/many"))
(views:set-point! side (file-tree-test:label-start tree "~/app/many"))
(file-tree-test:quiet!)

(test "point at the top of the tree is in sight" (test-runner:wait-until (lambda () (file-tree-test/sight:at-in-sight? side))))
