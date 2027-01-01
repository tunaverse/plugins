(library (health text)
  (export day-at today clock-at device-name)
  (import (chezscheme) (health days))

(define (day-at ms)
  "Returns the day it was here at MS."
  (let ([d (time-utc->date (make-time 'time-utc 0 (div ms 1000)))])
    (day-of (date-year d) (date-month d) (date-day d))))

(define (today)
  "Returns the day it is here."
  (day-at (* 1000 (time-second (current-time 'time-utc)))))

(define (clock-at ms)
  "Returns the time of day it was here at MS, as 13:24."
  (let ([d (time-utc->date (make-time 'time-utc 0 (div ms 1000)))])
    (format "~2,'0d:~2,'0d" (date-hour d) (date-minute d))))

(define (device-name device)
  "Names the kind of phone a source calls DEVICE."
  (cond
    [(equal? device "healthkit_ios") "iPhone"]
    [(equal? device "health_connect") "Android phone"]
    [else (or device "A phone")])))
