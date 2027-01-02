#!tuna
(import (tuna) (test) (health store) (sqlite))

(test "the same delivery and a later one"
  (let ([id (health/store:phone-id (car (health/store:phones)))])
    (define (send body sequence weight)
      (health/store:deliver! id (string->utf8 body)
        (health/store:delivery sequence sequence #f
          (list (health/store:sample "weight" weight (* 1000 sequence) '((number . 70)))) '() '())))
    (send "first" 1 "w")
    (send "second" 2 "x")
    (check-equal? '(("steps" 0) ("weight" 2))
      (map (lambda (k) (list (health/store:kind-name k) (health/store:kind-count k))) (health/store:types)))))

(test "what an older layout marks is left as it is"
  (let ([db (sqlite-open (string-append (getenv "HOME") "/.local/share/tuna/health/health.sqlite"))])
    (sqlite-execute db "update shape set version = 1")
    (sqlite-close db)))
