#!tuna
(import (tuna) (test) (activities store) (activities-test files))

(activities-test/files:register! 1)

(test "the next import completes it"
  (check-equal? '() (activities/store:activities))
  (check-equal? 'added (activities/store:outcome-status (activities/store:import-file! (activities-test/files:path "a.lst"))))
  (check-equal? 1 (length (activities/store:activities))))
