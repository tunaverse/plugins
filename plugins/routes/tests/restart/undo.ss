#!tuna
(import (tuna) (test) (web) (routes model))

(define (field key alist) (cdr (assq key alist)))

;; The route was planned, and an imported one before it emptied, by the Tuna
;; that ran before this one.
(test "undo brings back the routes before, lines and all"
  (check (routes/model:undo!))
  (check (routes/model:undo!))
  (let ([stretches (routes/model:stretches)])
    (check-equal? '(given given) (map (lambda (s) (field 'kind s)) stretches))
    (check-equal? '(done done) (map (lambda (s) (field 'state s)) stretches))))
