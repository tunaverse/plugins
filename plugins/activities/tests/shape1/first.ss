#!tuna
(import (tuna) (test) (activities store) (activities-test files) (activities-test made))

(activities-test/made:register! 1)

(test "made-up activities of a ride, a double and one to be deleted"
  (for-each (lambda (name start) (activities-test/made:import! name (activities-test/made:made 'running start 1000 "Watch" (activities-test/made:along 3))))
    '("a.lst" "b.lst" "c.lst" "d.lst" "e.lst")
    '(0 5000 10000 10005 20000))
  (call-with-output-file (activities-test/files:path "ids")
    (lambda (p)
      (write (map (lambda (name) (activities/store:activity-id (activities-test/made:of name))) '("a.lst" "b.lst" "c.lst")) p))))
