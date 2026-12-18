(import (tuna) (test) (test-user) (views) (layout) (editing) (editing-test scene))

(define (kind key command) (views:call-with-view (layout:selected-view) (lambda () (views:preview-kind (layout:selected-view) key command))))

(test "no key previews in the part mode, where keys select parts"
  (editing-test/scene:show! "abc" 2)
  (check-equal? "insert" (kind "<printing-char>" editing:self-insert))
  (test-user:press! "C-x w w")
  (check-equal? #t (layout:part-mode?))
  (check-equal? #f (kind "<printing-char>" editing:self-insert))
  (test-user:press! "RET")
  (check-equal? "insert" (kind "<printing-char>" editing:self-insert)))
