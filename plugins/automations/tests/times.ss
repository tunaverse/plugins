#!tuna
(import (tuna) (test) (automations times) (datetime))

(define zone (time-zone "America/Los_Angeles"))

(define (at year month day hour minute)
  (instant-seconds (zoned-date-time-instant
                     (plain-date-time->zoned-date-time (make-plain-date-time year month day hour minute) zone))))

(define (next text now) (automations/times:first-time (automations/times:parse text) now zone))

(define (times-after text now n)
  (let ([schedule (automations/times:parse text)])
    (let loop ([due (automations/times:first-time schedule now zone)] [n n] [acc '()])
      (if (= n 0)
          (reverse acc)
          (loop (automations/times:following-time schedule due due zone) (- n 1) (cons due acc))))))

(test "each form of When is read"
  (for-each (lambda (case) (check-equal? (cadr case) (automations/times:parse (car case))))
    '(("weekdays 9:00" (days (1 2 3 4 5) 9 0))
      ("daily 9:00" (days (1 2 3 4 5 6 7) 9 0))
      ("Daily 09:05" (days (1 2 3 4 5 6 7) 9 5))
      ("mon,thu 14:30" (days (1 4) 14 30))
      ("thu,mon 14:30" (days (1 4) 14 30))
      ("every 30 minutes" (every 1800))
      ("every 2 hours" (every 7200))
      ("in 30 minutes" (in 1800))
      ("in 2 minutes" (in 120))
      ("in 1 minute" (in 60))
      ("tomorrow 9:00" (tomorrow 9 0))
      ("2027-01-12 9:00" (on (2027 1 12) 9 0)))))

(test "anything else is refused"
  (for-each (lambda (text) (check-equal? (list text #f) (list text (automations/times:parse text))))
    '("" "9:00" "daily" "daily 24:00" "daily 9:60" "daily 9:5" "daily 9" "monday 9:00" "every 0 minutes"
      "every minute" "in 2 days" "in -1 minutes" "0 9 * * *" "tomorrow" "mon, thu 14:30" "2027-02-30 9:00" "2027-1-12 9:00" "2027-01-12")))

(test "each form's next time"
  ;; 2 January 2026 is a Friday.
  (let ([now (at 2026 1 2 10 0)])
    (check-equal? (at 2026 1 5 9 0) (next "weekdays 9:00" now))
    (check-equal? (at 2026 1 3 9 0) (next "daily 9:00" now))
    (check-equal? (at 2026 1 2 11 0) (next "daily 11:00" now))
    (check-equal? (at 2026 1 5 14 30) (next "mon,thu 14:30" now))
    (check-equal? (+ now 1800) (next "every 30 minutes" now))
    (check-equal? (+ now 1800) (next "in 30 minutes" now))
    (check-equal? (at 2026 1 3 9 0) (next "tomorrow 9:00" now))
    (check-equal? (at 2026 1 3 23 0) (next "tomorrow 23:00" now))
    (check-equal? (at 2027 1 12 9 0) (next "2027-01-12 9:00" now))
    ;; The clocks skip from 2:00 to 3:00 that night.
    (check-equal? (at 2026 3 8 3 30) (next "2026-03-08 2:30" now)))
  (check-equal? (list (at 2026 1 5 14 30) (at 2026 1 8 14 30) (at 2026 1 12 14 30))
                (times-after "mon,thu 14:30" (at 2026 1 2 10 0) 3))
  (check-equal? #f (automations/times:following-time '(in 1800) 100 100 zone))
  (check-equal? #f (automations/times:following-time '(tomorrow 9 0) 100 100 zone))
  (check-equal? #f (automations/times:following-time '(on (2027 1 12) 9 0) 100 100 zone)))

(test "a repeating interval keeps its rhythm after times are missed"
  (check-equal? 1900 (automations/times:following-time '(every 300) 1000 1650 zone))
  (check-equal? 1600 (automations/times:latest-time '(every 300) 1000 1650 zone))
  (check-equal? 1000 (automations/times:latest-time '(every 300) 1000 1000 zone))
  (check-equal? (at 2026 1 9 9 0)
    (automations/times:latest-time (automations/times:parse "weekdays 9:00") (at 2026 1 5 9 0) (at 2026 1 10 12 0) zone)))

;; Clocks go from 2:00 to 3:00 on 8 March 2026, and from 2:00 back to
;; 1:00 on 1 November.
(test "a time the clocks skip runs just after, once"
  (check-equal? (list (at 2026 3 7 2 30) (at 2026 3 8 3 30) (at 2026 3 9 2 30))
                (times-after "daily 2:30" (at 2026 3 6 12 0) 3))
  (check-equal? (* 23 3600) (- (at 2026 3 8 3 30) (at 2026 3 7 3 30) 0)))

(test "a time the clocks repeat runs once, the first time"
  (let ([times (times-after "daily 1:30" (at 2026 10 31 12 0) 2)])
    (check-equal? (list (at 2026 11 1 1 30) (at 2026 11 2 1 30)) times)
    (check-equal? (* 25 3600) (- (cadr times) (car times)))
    ;; Half an hour after its first 1:30 the clock says 1:00 again.
    (check-equal? (cadr times) (next "daily 1:30" (+ (car times) 1800)))))
