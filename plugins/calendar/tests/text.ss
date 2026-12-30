#!tuna
(import (tuna) (test) (options) (calendar text) (only (datetime) make-plain-date make-plain-date-time plain-date-time->zoned-date-time
  time-zone zoned-date-time-instant plain-date->iso8601))

(define (hm h m) (+ (* 60 h) m))

(define (date y m d) (make-plain-date y m d))

(test "with the 24-hour clock a time reads 9:00"
  (check-equal? '("9:00" "14:00–15:30" "0:00" "21:00–1:00")
    (list (calendar/text:time (hm 9 0)) (calendar/text:range (hm 14 0) (hm 15 30)) (calendar/text:time (hm 24 0))
      (calendar/text:range (hm 21 0) (hm 25 0)))))

(test "with the 12-hour clock a time reads 9am, and a range names its half once"
  (options:set! calendar/text:clock 12)
  (check-equal? '("9am" "12:30pm" "12am" "9–10:15am" "11am–1pm" "9pm–1am")
    (list (calendar/text:time (hm 9 0)) (calendar/text:time (hm 12 30)) (calendar/text:time 0)
      (calendar/text:range (hm 9 0) (hm 10 15)) (calendar/text:range (hm 11 0) (hm 13 0))
      (calendar/text:range (hm 21 0) (hm 25 0))))
  (options:set! calendar/text:clock 24))

(test "a week's title gives both years when it spans two, and its week is its Thursday's"
  (check-equal? "28 December 2026 – 3 January 2027, week 53" (calendar/text:week-title (date 2026 12 28)))
  (check-equal? "4 – 10 January 2027, week 1" (calendar/text:week-title (date 2027 1 4)))
  (check-equal? "28 June – 4 July 2027, week 26" (calendar/text:week-title (date 2027 6 28)))
  (check-equal? "30 Dec 2026 – 1 Jan 2027" (calendar/text:days-title (date 2026 12 30) (date 2027 1 1))))

(test "a week starts on Monday, or on the day week-start names"
  (check-equal? "2026-12-28" (plain-date->iso8601 (calendar/text:week-first (date 2027 1 3))))
  (options:set! calendar/text:week-start 'sunday)
  (check-equal? "2027-01-03" (plain-date->iso8601 (calendar/text:week-first (date 2027 1 3))))
  (check-equal? "2026-12-27" (plain-date->iso8601 (calendar/text:week-first (date 2027 1 2))))
  (check-equal? 53 (calendar/text:week-number (date 2026 12 27)))
  (options:set! calendar/text:week-start 'monday))

(test "how long an event lasts and how far it is read as words"
  (check-equal? '("45 min" "1 h" "1 h 30") (map calendar/text:duration '(45 60 90)))
  (let* ([zone (time-zone "Europe/London")]
         [at (lambda (h m) (plain-date-time->zoned-date-time (make-plain-date-time 2027 1 4 h m) zone))]
         [now (lambda (h m) (zoned-date-time-instant (at h m)))])
    (check-equal? '("in 1 h 48 min" "now, 18 min left" #f)
      (list (calendar/text:relative (at 12 30) (at 13 30) (now 10 42))
        (calendar/text:relative (at 12 30) (at 13 30) (now 13 12))
        (calendar/text:relative (at 12 30) (at 13 30) (now 14 0))))
    (let ([next-day (lambda (day) (plain-date-time->zoned-date-time (make-plain-date-time 2027 1 day 14 0) zone))])
      (check-equal? '("tomorrow" "in 2 days")
        (list (calendar/text:relative (next-day 5) (next-day 5) (now 10 0))
          (calendar/text:relative (next-day 6) (next-day 6) (now 10 0)))))))
