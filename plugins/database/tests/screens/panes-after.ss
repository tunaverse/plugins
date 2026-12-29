#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (layout) (views) (database) (database table) (database grid) (database-test shop))

(define (blank) (filter (lambda (v) (not (views:buffer v))) (layout:views)))
(define (shown) (map (lambda (v) (buffers:name (views:buffer v))) (filter views:buffer (layout:views))))

(test "a view that showed the row view or Changes shows the table or is gone"
  (database-test/shop:wait-until (lambda () (and (null? (blank)) (member "panes:t" (shown)))))
  (check-equal? '() (filter (lambda (b) (string=? "*changes: panes*" (buffers:name b))) (buffers:all)))
  ;; The row view, left open, is opened again by the table's first rows.
  (check-equal? '() (filter (lambda (v) (and (string=? "panes:t row" (buffers:name (views:buffer v))) (null? (database-test/shop:texts "database-field")))) (layout:views))))
