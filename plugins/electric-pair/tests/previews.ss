(import (tuna) (test) (test-user) (options) (views) (layout) (editing) (chez-scheme) (electric-pair) (sexp-test scene))

(define (kind key command) (views:call-with-view (layout:selected-view) (lambda () (views:preview-kind (layout:selected-view) key command))))

(test "DEL does not preview where it may delete a pair, and typing still does"
  (sexp-test/scene:show! "(|)")
  (options:set! electric-pair:mode #t)
  (check-equal? #f (kind "DEL" editing:delete-backward-char))
  (check-equal? "insert" (kind "<printing-char>" editing:self-insert))
  (options:set! electric-pair:mode #f)
  (check-equal? "erase-back" (kind "DEL" editing:delete-backward-char)))
