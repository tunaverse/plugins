#!tuna
(import (tuna) (test) (dired))

;; A zone with daylight saving, for the whole process: libc reads TZ again
;; only in tzset, and Chez's own dates, which these tests compare with,
;; come from libc.
(putenv "TZ" "America/New_York")
(load-shared-object #f)
((foreign-procedure "tzset" () void))

(define half-year 15778476)

(define month-names '#("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(define (ls-time seconds clock?)
  (let ([d (time-utc->date (make-time 'time-utc 0 seconds))])
    (format "~a ~2@a ~a" (vector-ref month-names (- (date-month d) 1)) (date-day d)
      (if clock? (format "~2,'0d:~2,'0d" (date-hour d) (date-minute d)) (format "~5@a" (date-year d))))))

(define (now) (time-second (current-time 'time-utc)))

(test "a time more than six months ago gives its date and year in the local zone, across daylight-saving days and a new year"
  (check-equal? '("Dec 31  1969" "Sep 13  2020" "Mar  7  2020" "Mar  8  2020" "Oct 31  2020" "Nov  1  2020" "Dec 31  2020" "Jan  1  2021")
    (map dired:time-text '(0 1600000000 1583643599 1583643600 1604203199 1604203200 1609477199 1609477200))))

(test "a time from six months ago to now gives the clock, and a time just past six months or in the future the year"
  (let loop ()
    (let* ([at (now)]
           [times (map (lambda (ago) (- at ago))
                    (list 0 60 3600 86400 (* 100 86400) (- half-year 1) half-year (+ half-year 1) -1 (* -40 86400)))]
           [texts (map dired:time-text times)])
      (if (= at (now))
          (check-equal? (map ls-time times '(#t #t #t #t #t #t #f #f #f #f)) texts)
          (loop)))))
