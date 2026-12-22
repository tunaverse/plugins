(import (tuna) (test) (test-runner) (test-user) (buffers) (views) (layout) (sidebar) (files) (file-tree) (files-test) (file-tree-test))

(define b (file-tree:buffer))

(test "the one root is the folder of the file edited, and follows it"
  (file-tree-test:visit! "~/notes/n.txt")
  (file-tree-test:press! "C-x C-n")
  (file-tree-test:wait-shown b '("~/notes" "~/notes/n.txt"))
  (file-tree-test:visit! "~/Code/library/src/l.ss")
  (file-tree-test:wait-shown b '("~/Code/library/src" "~/Code/library/src/l.ss"))
  (check-equal? '("~/Code/library/src") (file-tree-test:open-folders b)))
