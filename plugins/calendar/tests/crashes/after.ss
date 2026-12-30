#!tuna
(import (tuna) (test) (options) (sqlite) (calendar store) (calendar-test events))

(options:set! calendar/store:zone "Europe/London")

(define die! calendar-test/events:die!)
(define at calendar-test/events:at)
(define add! calendar-test/events:add!)
(define (titles) (calendar-test/events:titles (calendar-test/events:day 3 10) (calendar-test/events:day 3 11)))
(define (safe) (car (calendar/store:events (calendar-test/events:day 3 10) (calendar-test/events:day 3 11))))
(define (safe-id) (car (calendar/store:occurrence-ref (safe))))

(test "what was there is there, as it was"
  (calendar/store:open!)
  (check-equal? '("Safe") (titles))
  (check-equal? 9 (quotient (calendar/store:start-minute (safe)) 60))
  (check (calendar-test/events:intact?)))
