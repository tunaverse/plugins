#!tuna
(import (tuna) (test) (test-runner) (test-user) (jobs) (buffers) (views) (layout) (files) (files-test) (ui) (file-tree) (file-tree-test))

(define reads 0)
(advice-add! jobs:call (lambda (next worker input) (set! reads (+ reads 1)) (next worker input)))

(file-tree-test:delete! "~/app/gone")
(define b (file-tree:buffer))

(test "a tree no view draws reads nothing"
  (views:set-buffer! (layout:selected-view) (buffers:make "*nothing*" ""))
  (file-tree-test:quiet!)
  (check-equal? '(0 ()) (list reads (file-tree-test:rows b))))

(test "drawn, it shows the pinned folders with the folders that were open and still exist, and a closed root closed; one renamed stays open"
  (views:set-buffer! (layout:selected-view) b)
  (file-tree-test:wait-shown b '("~/app" "~/app/shut" "~/app/src" "~/app/src/deep" "~/app/src/deep/x.txt" "~/notes"))
  (ui:expand-tree-row! b (files-test:expand "~/app/shut"))
  (file-tree-test:wait-shown b
    '("~/app" "~/app/shut" "~/app/shut/inner" "~/app/shut/inner/z.txt" "~/app/src" "~/app/src/deep" "~/app/src/deep/x.txt" "~/notes"))
  (files:rename-file (files-test:expand "~/app/src") (files-test:expand "~/app/zoo"))
  (file-tree-test:make! "~/app/late.txt")
  (file-tree-test:wait-shown b
    '("~/app" "~/app/shut" "~/app/shut/inner" "~/app/shut/inner/z.txt" "~/app/zoo" "~/app/zoo/deep" "~/app/zoo/deep/x.txt" "~/app/late.txt" "~/notes"))
  (ui:tree-collapse-all b)
  (file-tree-test:quiet!))
