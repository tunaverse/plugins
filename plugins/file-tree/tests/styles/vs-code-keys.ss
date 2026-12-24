#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (ask) (buffers) (views) (layout) (sidebar) (outline-list) (files) (file-operations) (file-tree)
        (files-test) (file-tree-test))

(define b (file-tree:buffer))

(test "C-E shows the fixed folders over an outline, the file edited is revealed, <f2> renames, <delete> deletes and C-b closes the panel"
  (file-tree-test:visit! "~/Code/library/src/l.ss")
  (file-tree-test:press! "C-E")
  (file-tree-test:wait-at "~/Code/library/src/l.ss")
  (check-equal? '("~/Code/app" "~/Code/app/a.txt" "~/Code/library" "~/Code/library/src" "~/Code/library/src/l.ss") (file-tree-test:shown b))
  (check (memq (outline-list:buffer) (map views:buffer (layout:views))))
  (file-tree-test:go! "~/Code/app/a.txt")
  (options:set! ask:file-name-reader (files-test:answer "~/Code/app/b.txt"))
  (file-tree-test:press! "<f2>")
  (file-tree-test:wait-at "~/Code/app/b.txt")
  (options:set! file-operations:deletion-confirmer (files-test:answer #t))
  (file-tree-test:press! "<delete>")
  (file-tree-test:wait-shown b '("~/Code/app" "~/Code/library" "~/Code/library/src" "~/Code/library/src/l.ss"))
  (file-tree-test:press! "C-b")
  (check-equal? #f (memq b (map views:buffer (layout:views)))))
