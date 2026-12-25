#!tuna
(import (tuna) (test) (activities store))

(test "only what an earlier run completed is there"
  (check-equal? 1 (length (activities/store:activities))))
