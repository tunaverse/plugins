#!tuna
(import (tuna) (test) (test-runner) (buffers) (views) (layout) (files-test) (ui) (file-tree) (file-tree-test))

(file-tree-test:make! "~/app/src/deep/x.txt" "~/app/gone/y.txt" "~/app/shut/inner/z.txt" "~/notes/n.txt")

(define b (file-tree:buffer))
(views:set-buffer! (layout:selected-view) (buffers:make "*nothing*" ""))
(file-tree-test:quiet!)
(file-tree:pin-folder "~/app" #f)
(file-tree:pin-folder "~/notes" #f)
(views:set-buffer! (layout:selected-view) b)
(file-tree-test:wait-shown b '("~/app" "~/app/gone" "~/app/shut" "~/app/src" "~/notes" "~/notes/n.txt"))
(for-each (lambda (path) (ui:expand-tree-row! b (files-test:expand path)))
          '("~/app/src" "~/app/src/deep" "~/app/gone" "~/app/shut" "~/app/shut/inner"))
(for-each (lambda (path) (ui:collapse-tree-row! b (files-test:expand path))) '("~/app/shut" "~/notes"))
(file-tree-test:wait-shown b
  '("~/app" "~/app/gone" "~/app/gone/y.txt" "~/app/shut" "~/app/src" "~/app/src/deep" "~/app/src/deep/x.txt" "~/notes"))
