#!tuna
(import (tuna) (test) (test-runner) (test-user) (timers) (agents) (sidebar) (views) (layout) (agent-list) (agent-list-test))

(agent-list-test:make-projects!)

(timers:hold-clock!)

(define (minute!)
  (timers:advance! 60)
  (test-user:settle))

(define (toggle!)
  (views:call-with-view (layout:selected-view) sidebar:toggle)
  (test-user:settle))

(define (age) (agent-list-test:text "Done" "agent-list-age"))

(test "an age on the screen goes on with the minutes"
  (agent-list-test:list!)
  (let ([ended (let ([now (current-time 'time-utc)]) (make-time 'time-utc (time-nanosecond now) (- (time-second now) 59)))])
    (agent-list-test:idle "Done" agent-list-test:shop [turn (agents:turn (agents:outcome finished) ended)])
    (check-equal? "now" (age))
    (test-runner:wait-for-value "1m" (lambda () (agents:age-text (agent-list-test:agent "Done"))))
    (minute!)
    (check-equal? "1m" (age))))

(test "a list that is drawn is drawn again each minute, for its ages; one that is closed starts no timer"
  (agent-list-test:desk!)
  (when (memq (agent-list-test:view) (layout:views)) (toggle!))
  (minute!)
  (let ([others (length (timers:live))])
    (define (own) (- (length (timers:live)) others))
    (check-equal? 0 (own))
    (toggle!)
    (agent-list-test:idle "One" agent-list-test:shop)
    (check-equal? 1 (own))
    (minute!)
    (check-equal? 1 (own))
    (toggle!)
    (minute!)
    (check-equal? 0 (own))))
