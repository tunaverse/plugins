#!tuna
(import (tuna) (test) (test-runner) (processes) (processes-test holding))

(define kept (processes-test/holding:kept "attached-program"))

(test "a second Tuna of the data folder finds the program attached to the first, held elsewhere, and starts no duplicate"
  (check-equal? '() (processes-test/holding:held))
  (check-equal? #f (processes-test/holding:reattach (processes-test/holding:make-recorder) (car kept)))
  (check-equal? (list (list (car kept) #t '("sleep" "600") #f))
    (map (lambda (h) (list (processes:held-id h) (processes:held-elsewhere? h) (processes:held-command-line h) (processes:held-status h)))
         (processes-test/holding:held-anywhere)))
  (check (processes-test/holding:running? (cadr kept))))
