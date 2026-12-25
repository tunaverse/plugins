#!tuna
(import (tuna) (test) (activities store) (activities-test files))

(activities-test/files:register! 1)
(test "an activity, named"
  (let ([o (activities/store:import-file! (activities-test/files:write! (activities-test/files:path "a.lst")
                                            (list (activities-test/files:recording 1700000000 100))))])
    (activities/store:rename! (car (activities/store:outcome-activities o)) "Kept")))
