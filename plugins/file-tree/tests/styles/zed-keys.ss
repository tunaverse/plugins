#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (views) (layout) (layout-tabs) (sidebar) (files) (file-tree) (files-test) (file-tree-test))

(test "the panel is at the right, and one click opens a file and selects it"
  (file-tree-test:visit! "~/notes/n.txt")
  (file-tree:show)
  (file-tree-test:wait-shown (file-tree:buffer) '("~/Code/app" "~/Code/app/a.txt" "~/Code/library" "~/Code/library/src" "~/notes" "~/notes/n.txt"))
  (check (layout-tabs:side-tabs (layout:direction right) 50))
  (file-tree-test:click! "~/Code/app/a.txt")
  (file-tree-test:wait-visiting "~/Code/app/a.txt"))
