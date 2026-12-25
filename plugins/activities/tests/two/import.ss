#!tuna
(import (tuna) (test) (activities store) (activities importing) (activities-test files))

(activities-test/files:register! 1)

(test "every file added or found"
  (let ([results (activities-test/files:import-folder! (activities-test/files:path "forty"))])
    (check-equal? #f (activities/importing:interruption))
    (check-equal? 40 (length results))
    (check (for-all (lambda (r) (memq (activities/store:outcome-status (cdr r)) '(added known))) results))))
