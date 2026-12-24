#!tuna
(import (tuna) (test) (test-runner) (agents) (terminal-agents-test restarting))

(define (by-title facts) (list-sort (lambda (a b) (string<? (car a) (car b))) facts))

(define (described) (by-title (map (lambda (a) (list (agents:title a) (agents:description a))) (agents:all))))

(define (lost title) (list title "Failed: its terminal ended while no Tuna ran"))

(test "agents whose terminals ended with no Tuna to see it have failed if they worked or waited, keep an end not seen, and leave else"
  (test-runner:wait-for-value
    (by-title (append (map lost '("asking" "aside")) '(("done" "Finished: All done") ("failed" "Failed: No network"))
            (map lost '("working" "wrapped" "exits" "finishes" "is killed" "asks" "leaves" "goes"))))
    described))
