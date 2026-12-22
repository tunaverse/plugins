(import (tuna) (test) (test-user) (test-runner) (pi-chat-test kept))

(define cut-off "Failed: Pi ended in the middle of its turn")

(test "a turn whose Pi ended while no Tuna ran has failed; one that was over before has finished; a Pi that rested is as it was"
  (test-runner:wait-for-value `(("ended" finished #f #f "Finished: Done while away" ()) ("lost" failed #t #f ,cut-off ()) ("resting" idle #f #f "Idle" ()))
    pi-chat-test/kept:states)
  (test-user:settle)
  (let ([told (getprop 'pi-chat-test 'told '())])
    (check-equal? '(("lost" failed)) (filter (lambda (change) (eq? 'failed (cadr change))) (map (lambda (change) (list (car change) (caddr change))) told)))
    (check-equal? #f (assoc "resting" told))))
