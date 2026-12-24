#!tuna
(import (tuna) (test) (proced) (proced-test) (system-processes) (processes) (options) (echo-area) (minibuffer) (completion)
        (command-picker))

;; A zone with daylight saving, for the whole process: libc reads TZ again
;; only in tzset, and Chez's own dates, which these tests compare with,
;; come from libc.
(putenv "TZ" "America/New_York")
(load-shared-object #f)
((foreign-procedure "tzset" () void))

(define month-names '#("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(define (now) (time-second (current-time 'time-utc)))

(define (local seconds) (time-utc->date (make-time 'time-utc 0 seconds)))

(define (ps-start seconds)
  (let ([d (local seconds)] [today (local (now))])
    (cond
      [(< (date-year d) (date-year today)) (format "  ~a" (date-year d))]
      [(and (= (date-day d) (date-day today)) (= (date-month d) (date-month today)))
       (format " ~2,'0d:~2,'0d" (date-hour d) (date-minute d))]
      [else (format "~a ~2@a" (vector-ref month-names (- (date-month d) 1)) (date-day d))])))

(define year (date-year (local (now))))

(define (local-seconds month day hour) (time-second (date->time-utc (make-date 0 0 0 hour day month year))))

(define starts
  (list 1600000000 1583643600 (- (local-seconds 1 1 0) 1) (local-seconds 1 1 0) (local-seconds 1 5 12) (- (now) 60) (- (now) 3600)
        (- (now) 86400) (+ (now) 86400) (+ (now) (* 400 86400))))

(define sleeps (map (lambda (s) (proced-test:start-sleep!)) starts))

(define given (map (lambda (p s) (cons (processes:pid p) s)) sleeps starts))

(define (given-start next row)
  (cond
    [(assv (system-processes:row-pid row) given) => cdr]
    [else (next row)]))

(advice-add! system-processes:row-start given-start)

(proced-test:only-ours!)

(options:set! proced:auto-update? #f)

(test "Start gives the clock today, the month and day earlier this year or in a later one, and the year before this one, in the local zone"
  (proced-test:open!)
  (proced-test:wait-for-rows (length sleeps))
  (let ([shown (map (lambda (p) (proced-test:cell-text (proced-test:line-of-pid (processes:pid p)) 'proced:start)) sleeps)])
    (check-equal? '("  2020" "  2020") (list-head shown 2))
    (check-equal? (map ps-start starts) shown)))
