#!tuna
(import (tuna) (test-runner) (buffers) (views) (layout) (files-test) (ui) (file-tree) (file-tree-test))

(file-tree-test:make! "~/app/src/x.txt" "~/app/shut/z.txt" "~/notes/n.txt")

(define b (file-tree:buffer))
(views:set-buffer! (layout:selected-view) (buffers:make "*nothing*" ""))
(file-tree-test:quiet!)
(file-tree:pin-folder "~/app" #f)
(file-tree:pin-folder "~/notes" #f)
(views:set-buffer! (layout:selected-view) b)
(file-tree-test:wait-shown b '("~/app" "~/app/shut" "~/app/src" "~/notes" "~/notes/n.txt"))
(file-tree-test:open! b "~/app/src" '("~/app" "~/app/shut" "~/app/src" "~/app/src/x.txt" "~/notes" "~/notes/n.txt"))
