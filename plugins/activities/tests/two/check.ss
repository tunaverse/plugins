#!tuna
(import (tuna) (test) (activities store))

(test "each once"
  (check-equal? 40 (length (activities/store:activities))))
