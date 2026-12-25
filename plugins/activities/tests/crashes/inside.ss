#!tuna
(import (tuna) (test) (activities store) (activities-test files))

(activities-test/files:register! 1)

(define (die!) (system (format "kill -9 ~a" (get-process-id))) (sleep (make-time 'time-duration 0 10)))

(advice-add! activities/store:%write-recordings! (lambda (next . arguments) (apply next arguments) (die!)))

(test "killed inside the transaction"
  (check-equal? '() (activities/store:activities))
  (activities/store:import-file! (activities-test/files:path "a.lst")))
