#!tuna
(import (tuna) (test) (activities store) (activities-test files))

(activities-test/files:register! 1)

(test "forty files, and the database made"
  (activities-test/files:folder! "forty"
    (map (lambda (i) (cons (format "~a.lst" i) (list (activities-test/files:recording (+ 1700000000 (* i 100000)) 3000))))
      (iota 40)))
  (check-equal? '() (activities/store:activities)))
