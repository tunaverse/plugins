#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (views) (layout) (sidebar) (files) (file-tree) (files-test) (file-tree-test))

(define b (file-tree:buffer))

(test "M-0 goes to the named projects, u to the row above, and o v opens a file in a new view below the one used last"
  (file-tree-test:visit! "~/notes/n.txt")
  (file-tree-test:press! "M-0")
  (file-tree-test:wait-shown b '("~/Code/tuna" "~/Code/tuna/t.txt" "~/notes" "~/notes/n.txt"))
  (check-equal? '("Tuna" "t.txt" "Notes" "n.txt") (file-tree-test:labels b))
  (file-tree-test:go! "~/Code/tuna/t.txt")
  (let ([before (length (layout:views))])
    (file-tree-test:press! "o v")
    (file-tree-test:wait-visiting "~/Code/tuna/t.txt")
    (check-equal? (+ before 1) (length (layout:views)))
    (check (exists (lambda (v) (equal? (files-test:expand "~/notes/n.txt") (files:path (views:buffer v)))) (layout:views))))
  (file-tree-test:press! "M-0 u")
  (check-equal? "~/Code/tuna" (file-tree-test:at)))
