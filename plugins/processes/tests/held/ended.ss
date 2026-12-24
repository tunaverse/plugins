#!tuna
(import (tuna) (test-runner) (processes) (processes-test holding))

;; The program ends once its Tuna has, so its exit reaches no Tuna.
(define p (processes-test/holding:start (processes-test/holding:make-recorder)
            '("sh" "-c" "while [ ! -e gone ]; do sleep 0.05; done; exit 3") 'drop))
(test-runner:wait-until (lambda () (processes:pid p)))
(processes-test/holding:keep! "ended-program" (list (processes:pid p) (processes-test/holding:parent (processes:pid p))))
