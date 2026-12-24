#!tuna
(import (tuna) (test) (buffers) (views) (layout) (file-tree) (file-tree-test))

(test "what was closed stays closed after the next restart"
  (let ([b (file-tree:buffer)])
    (views:set-buffer! (layout:selected-view) b)
    (file-tree-test:wait-shown b '("~/app" "~/notes"))))
