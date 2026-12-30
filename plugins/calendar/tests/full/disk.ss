#!tuna
(import (tuna) (test) (options) (sqlite) (calendar store) (calendar-test events))

(options:set! calendar/store:zone "Europe/London")

(define die! calendar-test/events:die!)
(define at calendar-test/events:at)
(define add! calendar-test/events:add!)
(define (titles) (calendar-test/events:titles (calendar-test/events:day 3 10) (calendar-test/events:day 3 11)))
(define (safe) (car (calendar/store:events (calendar-test/events:day 3 10) (calendar-test/events:day 3 11))))
(define (safe-id) (car (calendar/store:occurrence-ref (safe))))

(define big (make-string 100000 #\x))

(define (fill n)
  (guard (c [(not (warning-only? c)) (values n (calendar-test/events:reason c))])
    (add! (format "~a ~a" n big) (at 3 10 9 0) (at 3 10 10 0))
    (fill (+ n 1))))

(test "the disk fills"
  (check-equal? 0 (system "df -P \"$HOME/.local/share/tuna/calendar\" | grep -q '^tmpfs '"))
  (calendar/store:open!)
  (let-values ([(added said) (fill 0)])
    (check (> added 0))
    (check-equal? "The calendar cannot be written: the disk is full" said)
    (check-equal? added (length (titles)))
    (check (calendar-test/events:intact?))))
