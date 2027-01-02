(library (health days)
  (export day-of day-parts day-year weekday day->string string->day add-months months-before year-start ms-a-day)
  (import (chezscheme))

  ;; A day is a count of days from 1 January 1970, in whatever zone it was
  ;; taken. A time in milliseconds is in UTC.

  (define ms-a-day 86400000)

  (define (day-of year month day)
    (let* ([y (if (<= month 2) (- year 1) year)]
           [era (div y 400)]
           [of-era (- y (* era 400))]
           [of-year (+ (div (+ (* 153 (+ month (if (> month 2) -3 9))) 2) 5) day -1)])
      (+ (* era 146097) (* of-era 365) (div of-era 4) (- (div of-era 100)) of-year -719468)))

  (define (day-parts day)
    "Returns the year, month and day of the month of DAY."
    (let* ([z (+ day 719468)]
           [era (div z 146097)]
           [of-era (- z (* era 146097))]
           [years (div (- of-era (div of-era 1460) (- (div of-era 36524)) (div of-era 146096)) 365)]
           [of-year (- of-era (- (+ (* 365 years) (div years 4)) (div years 100)))]
           [mp (div (+ (* 5 of-year) 2) 153)]
           [month (if (< mp 10) (+ mp 3) (- mp 9))])
      (values (+ (* era 400) years (if (<= month 2) 1 0))
              month
              (+ (- of-year (div (+ (* 153 mp) 2) 5)) 1))))

  (define (day-year day) (let-values ([(y m d) (day-parts day)]) y))

  (define (weekday day) "0 for Monday to 6 for Sunday." (mod (+ day 3) 7))

  (define (day->string day)
    (let-values ([(y m d) (day-parts day)]) (format "~4,'0d-~2,'0d-~2,'0d" y m d)))

  (define (string->day text)
    "Returns the day of a date written YYYY-MM-DD, or #f."
    (and (string? text)
         (= (string-length text) 10)
         (char=? (string-ref text 4) #\-)
         (char=? (string-ref text 7) #\-)
         (let ([y (string->number (substring text 0 4) 10)] [m (string->number (substring text 5 7) 10)]
               [d (string->number (substring text 8 10) 10)])
           (and (fixnum? y) (fixnum? m) (fixnum? d) (<= 1 m 12) (<= 1 d 31) (day-of y m d)))))

  (define (add-months day n)
    "Returns the first day of the month N months after DAY's."
    (let-values ([(y m d) (day-parts day)])
      (let ([at (+ (* y 12) (- m 1) n)])
        (day-of (div at 12) (+ (mod at 12) 1) 1))))

  (define (months-before day n)
    "Returns the day N months before DAY, on its day of the month or on the month's last where it has no such day."
    (let-values ([(y m d) (day-parts day)])
      (min (+ (add-months day (- n)) d -1) (- (add-months day (- 1 n)) 1))))

  (define (year-start year) (day-of year 1 1)))
