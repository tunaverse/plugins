#!tuna
(import (tuna) (test) (buffers) (runs) (runs-test))

;; A zone with daylight saving, for the whole process: libc reads TZ again
;; only in tzset, and Chez's own dates, which these tests compare with,
;; come from libc.
(putenv "TZ" "America/New_York")
(load-shared-object #f)
((foreign-procedure "tzset" () void))

(define (now) (time-second (current-time 'time-utc)))

(define (local-text seconds)
  (let ([d (time-utc->date (make-time 'time-utc 0 seconds))])
    (format "~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d:~2,'0d" (date-year d) (date-month d) (date-day d) (date-hour d)
      (date-minute d) (date-second d))))

(define (local-texts from to) (map (lambda (i) (local-text (+ from i))) (iota (+ (- to from) 1))))

(define (time-after text prefix)
  (let ([at (runs-test:index-of text prefix)])
    (and at (substring text (+ at (string-length prefix)) (+ at (string-length prefix) 19)))))

(test "a run's header and footer give its start and end in the local zone, to the second"
  (let* ([before (now)] [b (runs:start "*times*" "echo done" runs-test:home)])
    (runs-test:ended b)
    (let ([after (now)] [text (runs-test:text b)])
      (check (member (time-after text "Run started at ") (local-texts before after)))
      (check (member (time-after text "Run finished at ") (local-texts before after))))
    (buffers:kill! b)))
