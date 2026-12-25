#!tuna
(import (tuna) (test) (activities store) (activities-test files))

(activities-test/files:register! 1)

(define (die!) (system (format "kill -9 ~a" (get-process-id))) (sleep (make-time 'time-duration 0 10)))

(advice-add! activities/store:%transaction (lambda (next db thunk) (die!)))

(test "killed after the file is kept"
  (activities/store:import-file! (activities-test/files:write! (activities-test/files:path "a.lst")
                                   (list (activities-test/files:recording 1700000000 100)))))
