#!tuna
(import (tuna) (test) (agents) (agents-test) (agents-test kept))

(test "one that had gone is there at once; the others come back with their source's first word, which says nothing yet"
  (check-equal? '("Gone") (map agents:title (agents:all)))
  (agents-test/kept:tell-starting!)
  (check-equal? '(starting "Mine") (let ([a (agents-test:agent "working")]) (list (agents:status a) (agents:title a))))
  (check-equal? '() (agents-test:take-statuses!)))

(test "every state is as it was, set aside and seen included, and nothing is told as new"
  (agents-test/kept:tell-all!)
  (check-equal? agents-test/kept:expected (agents-test/kept:states))
  (check-equal? '() (agents-test:take-statuses!)))

(test "what changed meanwhile is told once"
  (agents-test:tell! "working" (agents-test:idle "Working" [turn (agents:turn (agents:outcome finished) (agents-test:time 1893456001000))]))
  (check-equal? '(("Mine" working finished)) (agents-test:take-statuses!)))

(test "an agent whose program ended while no Tuna ran goes as any other: a failure is told, one that rested leaves"
  (agents:gone! agents-test:source "stopped-untold" (agents-test:failed "exited with code 137"))
  (agents:gone! agents-test:source "idle-untold")
  (check-equal? '(("Stopped untold" working failed) ("Idle untold" idle #f)) (agents-test:take-statuses!))
  (let ([a (agents-test:agent "stopped-untold")])
    (check-equal? '(#t "Failed: exited with code 137") (list (agents:needs-you? a) (agents:description a))))
  (check-equal? #f (agents-test:agent "idle-untold")))
