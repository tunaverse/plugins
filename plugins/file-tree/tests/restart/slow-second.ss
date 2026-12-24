#!tuna
(import (tuna) (test) (test-runner) (jobs) (buffers) (views) (layout) (files-test) (file-tree) (file-tree-test))

(define held? #f)
(advice-add! jobs:call
  (lambda (next worker input)
    (when (and (pair? input) (equal? (car input) (files-test:expand "~/app/")))
      (set! held? #t)
      (suspend (lambda (resume) (void))))
    (next worker input)))

(define b (file-tree:buffer))

(test "Tuna ends while a folder is still being read and another shows its rows"
  (views:set-buffer! (layout:selected-view) b)
  (file-tree-test:wait-shown b '("~/app" "~/notes" "~/notes/n.txt"))
  (check held?))
