#!tuna
(import (tuna) (test-runner) (processes) (processes-test holding))

;; Writes A by the million, and to the file WRITTEN how many it has.
(define (flooding mode millions written)
  (let ([p (processes-test/holding:start (processes-test/holding:make-recorder)
             (list "sh" "-c" (format "read x; sleep 1; for i in $(seq ~a); do head -c 1000000 /dev/zero | tr '\\000' a; echo $i > ~a; done; echo; echo done" millions written)) mode)])
    (processes:send! p "go\n")
    (processes:id p)))

(processes-test/holding:keep! "flood-programs" (list (flooding 'wait 100 "waiting-written") (flooding 'drop 1 "dropping-written")))
(test-runner:wait-until
  (lambda () (for-all (lambda (p) (processes:pid p)) (processes:all))))
