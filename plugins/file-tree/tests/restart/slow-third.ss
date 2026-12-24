#!tuna
(import (tuna) (test) (buffers) (views) (layout) (file-tree) (file-tree-test))

(test "the folders open below it are open at the next start"
  (let ([b (file-tree:buffer)])
    (views:set-buffer! (layout:selected-view) b)
    (file-tree-test:wait-shown b '("~/app" "~/app/shut" "~/app/src" "~/app/src/x.txt" "~/notes" "~/notes/n.txt"))))
