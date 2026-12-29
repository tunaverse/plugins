#!tuna
(import (tuna) (test) (views) (buffers) (views-test session))

(define notes (views-test/session:make-notes!))
(define v (views-test/session:atom-view (views-test/session:make-host!)))

(buffers:promise! "*made-late*")
(buffers:promise! "*withdrawn*")

(test "a view waiting for a withdrawn name shows another buffer, and still has what waits for another name"
  (check-equal? #f (views:buffer v))
  (buffers:withdraw-promise! "*withdrawn*")
  (check-equal? notes (views:buffer v))
  (let ([late (buffers:make "*made-late*" "one\ntwo\nthree\n")])
    (check-equal? (list (list late) 4) (list (views:previous-buffers v) (views:last-point late)))))
