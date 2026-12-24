#!tuna
(import (tuna) (test) (test-runner) (commands) (processes) (processes-test holding) (processes-test restoring))

(define (event! e) (putprop 'processes-test 'events (cons e (getprop 'processes-test 'events))))

(test "a held program is reported only once every plugin has taken its programs back, though its own plugin is loaded, and stop-unclaimed waits as long"
  (test-runner:wait-until processes-test/restoring:restoring?)
  (let ([pids (cdr (processes-test/holding:kept "started-program"))]
        [stopping (spawn-task (lambda (restore) (commands:run processes:stop-unclaimed) (event! 'stopped)))])
    ;; Any asking under way has ended once one that starts later has.
    (test-runner:join (spawn-task (lambda (restore) (processes-test/holding:held))))
    (test-runner:join (spawn-task (lambda (restore) (processes-test/holding:held))))
    (check (for-all processes-test/holding:running? pids))
    (event! 'released)
    (processes-test/restoring:release!)
    (test-runner:join stopping)
    (check (processes-test/holding:ended-within? pids 3))
    (test-runner:wait-until (lambda () (= 3 (length (getprop 'processes-test 'events)))))
    (check-equal? 'released (car (reverse (getprop 'processes-test 'events))))))
