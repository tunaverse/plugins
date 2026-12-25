#!tuna
(import (tuna) (test) (activities store))

(test "nothing is read or written"
  (check-raises (lambda (c) (equal? "The activities were written by a newer version of the activities plugin" (condition-message c)))
    (activities/store:activities)))
