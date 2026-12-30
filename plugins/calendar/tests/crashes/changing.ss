#!tuna
(import (tuna) (test) (options) (sqlite) (calendar store) (calendar-test events))

(options:set! calendar/store:zone "Europe/London")

(define die! calendar-test/events:die!)
(define at calendar-test/events:at)
(define add! calendar-test/events:add!)
(define (titles) (calendar-test/events:titles (calendar-test/events:day 3 10) (calendar-test/events:day 3 11)))
(define (safe) (car (calendar/store:events (calendar-test/events:day 3 10) (calendar-test/events:day 3 11))))
(define (safe-id) (car (calendar/store:occurrence-ref (safe))))

(advice-add! calendar/store:%update-row! (lambda (next . arguments) (apply next arguments) (die!)))

(test "killed after a change's row, before the commit"
  (calendar/store:open!)
  (calendar/store:change! (safe-id) (calendar/store:data (safe-id))
    (calendar-test/events:data "Changed" (at 3 10 14 0) (at 3 10 15 0))))
