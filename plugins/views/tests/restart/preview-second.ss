#!tuna
(import (tuna) (test) (views) (buffers) (views-test session))

(define notes (views-test/session:make-notes!))
(define v (views-test/session:atom-view (views-test/session:make-host!)))

(test "a preview that ends leaves the view waiting, and its buffer comes to the place it had"
  (views:preview-buffer! v notes)
  (check-equal? notes (views:buffer v))
  (views:end-preview! v)
  (check-equal? #f (views:buffer v))
  (let ([late (buffers:make "late" "late\n")])
    (check-equal? (list late 3) (list (views:buffer v) (views:point v)))
    (check-equal? (list notes) (views:previous-buffers v))))
