#!tuna
(import (tuna) (test) (health store))

(test "a delivery"
  (let ([phone (health/store:pair! "/made-up")])
    (health/store:deliver! (health/store:phone-id phone) (string->utf8 "first")
      (health/store:delivery 1 1 #f (list (health/store:sample "weight" "w" 1000 '((number . 70))))
        '() '(("steps" "2026-01-02" 100 "count"))))))
