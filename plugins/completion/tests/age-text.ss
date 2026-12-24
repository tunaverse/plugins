#!tuna
(import (tuna) (test) (completion))

;; A zone with daylight saving, for the whole process: libc reads TZ again
;; only in tzset, and Chez's own dates, which these tests compare with,
;; come from libc.
(putenv "TZ" "America/New_York")
(load-shared-object #f)
((foreign-procedure "tzset" () void))

(define now (time-second (current-time 'time-utc)))

(define (at seconds) (make-time 'time-utc 0 seconds))

(define month-names '#("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(define (local seconds) (time-utc->date (make-time 'time-utc 0 seconds)))

(define (marginalia-date seconds)
  (let ([d (local seconds)])
    (if (< (date-year d) (date-year (local now)))
        (format "~a ~a ~2,'0d" (date-year d) (vector-ref month-names (- (date-month d) 1)) (date-day d))
        (format "~a ~2,'0d ~2,'0d:~2,'0d" (vector-ref month-names (- (date-month d) 1)) (date-day d) (date-hour d)
          (date-minute d)))))

(test "completion:age-text writes how long ago a time was in two units for two weeks, then its date, as Marginalia writes an age"
  (check-equal? '("0s ago" "5s ago" "1m 30s ago" "2h 10m ago" "3d ago" "0s ago")
    (map (lambda (ago) (completion:age-text (at (- now ago)))) '(0 5 90 7800 259200 -30)))
  (let ([old (date->time-utc (make-date 0 0 0 12 15 1 2020 (date-zone-offset (current-date))))])
    (check-equal? "2020 Jan 15" (completion:age-text old)))
  (check-raises assertion-violation? (completion:age-text 5))
  (check-raises assertion-violation? (completion:age-text (make-time 'time-duration 0 5))))

(test "a date from an earlier year gives the year first, in the local zone, across daylight-saving days and a new year"
  (check-equal? '("2020 Mar 07" "2020 Mar 08" "2020 Oct 31" "2020 Nov 01" "2020 Dec 31" "2021 Jan 01")
    (map (lambda (s) (completion:age-text (at s))) '(1583643599 1583643600 1604203199 1604203200 1609477199 1609477200))))

(test "a date two weeks or more ago gives its month, day and clock in the current year, and its year, month and day before it"
  (let* ([year (date-year (local now))]
         [new-year (time-second (date->time-utc (make-date 0 0 0 0 1 1 (- year 1))))]
         [times (list (- new-year 1) new-year (- now (* 14 86400)) (- now (* 20 86400)) (- now (* 100 86400)) (- now (* 300 86400)))])
    (check-equal? (map marginalia-date times) (map (lambda (s) (completion:age-text (at s))) times))))
