#!tuna
(import (tuna) (test) (test-runner) (jobs) (buffers) (views) (layout) (files-test) (file-tree) (file-tree-test) (file-tree-test sight))

(define tree (file-tree:buffer))
(define side (find (lambda (v) (eq? tree (views:buffer v))) (layout:views)))

(define gate #f)
(define (hold-many next worker input)
  (when (and (pair? input) (equal? (car input) (files-test:expand "~/app/many/")))
    (suspend (lambda (resume) (set! gate resume))))
  (next worker input))
(advice-add! jobs:call hold-many)

;; The folder answers while the page is still loading, as at a start.
(define released
  (spawn-task
    (lambda (restore)
      (test-runner:wait-until (lambda () (and gate (equal? "~/app/z.txt" (file-tree-test:at side)))))
      (gate void))))

(file-tree-test/sight:open-page!)

(test "after a restart the file in the user's window is revealed, and stays in sight as the folders open above it fill with rows"
  (test-runner:join released)
  (test-runner:wait-until (lambda () (= 202 (length (file-tree-test:rows tree)))))
  (file-tree-test:quiet!)
  (test-runner:wait-until (lambda () (file-tree-test/sight:at-in-sight? side))))
