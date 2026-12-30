#!tuna
(import (tuna) (test) (options) (sqlite) (calendar store) (calendar-test events))

(options:set! calendar/store:zone "Europe/London")

(define die! calendar-test/events:die!)
(define at calendar-test/events:at)
(define add! calendar-test/events:add!)
(define (titles) (calendar-test/events:titles (calendar-test/events:day 3 10) (calendar-test/events:day 3 11)))
(define (safe) (car (calendar/store:events (calendar-test/events:day 3 10) (calendar-test/events:day 3 11))))
(define (safe-id) (car (calendar/store:occurrence-ref (safe))))

(test "killed after the row an undo puts back, before the commit"
  (let ([gone (add! "Gone" (at 3 10 11 0) (at 3 10 12 0))])
    (calendar/store:remove! (car gone) (calendar/store:data (car gone)))
    (advice-add! calendar/store:%insert-row! (lambda (next . arguments) (apply next arguments) (die!)))
    (calendar/store:undo!)))
