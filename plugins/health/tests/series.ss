#!tuna
(import (tuna) (test) (health series) (health measures) (health graph) (health days) (health text))

(define steps (measure-of "steps" "count" #t #f))
(define weight (measure-of "weight" "kg" #t #t))
(define heart (measure-of "heart_rate" "bpm" #t #f))
(define skin (measure-of "skin_temperature" "°C" #t #f))
(define pressure (measure-of "blood_pressure" "mmHg" #t #f))

(define (date y m d) (day-of y m d))

;; A day as the store gives it: day, count, largest sum of one app,
;; lowest, highest, mean, second mean and the phone's total.
(define (day-row day count sum low high mean second total)
  (vector day count sum low high mean second total))

(define (values-of points) (map point-value points))

(define (marks points span) (marks-of points span (date 2025 1 1) (date 2026 1 1) (date 2026 1 1)))

(define (count-days measure day values)
  (points-of-days measure (map (lambda (i v) (day-row (+ day i) 1 v #f #f #f #f #f)) (iota (length values)) values)))

(define (night-record day app . stages)
  (define start (* (date 2025 1 day) 86400000))
  (define (at hours) (+ start (exact (round (* hours 3600000)))))
  (vector (date 2025 1 day) start (at (fold-left + 0 (map cadr stages))) 0 #f #f #f app #f
    (let loop ([stages stages] [from 0] [out '()])
      (if (null? stages)
          (reverse out)
          (let ([to (+ from (cadr (car stages)))])
            (loop (cdr stages) to
              (cons (vector (date 2025 1 day) (at from) (at to) 0 #f #f (car (car stages)) app #f '()) out)))))))

(test "a count's day is the phone's total, else its records' sum, else how many there are"
  (check-equal? '(420. 300. 2.)
    (values-of (points-of-days steps (list (day-row 1 3 300 #f #f #f #f 420)
                                       (day-row 2 3 300 #f #f #f #f #f)
                                       (day-row 3 2 #f #f #f #f #f #f))))))

(test "what is measured is its mean in the unit asked for, with its lowest and highest"
  (let ([p (car (points-of-days weight (list (day-row 1 2 #f 70 72 71 #f #f))))])
    (check-equal? '(1565 1543 1587)
      (map (lambda (v) (exact (round (* 10 v)))) (list (point-value p) (point-low p) (point-high p))))))

(test "the imperial units are those of what the phone sends"
  (define (shown type v) (let ([m (measure-of type #f #t #t)]) (figure-text m (convert m v) #f)))
  (check-equal? '("1.0 mi" "39.4 in" "3 ft" "100.0 lb" "2.2 mph")
    (list (shown "distance" 1609.344) (shown "height" 1.0) (shown "elevation_gained" 1.0)
      (shown "weight" 45.359237) (shown "walking_speed" 1.0))))

(define (dates from to) (list (day->string from) (day->string (- to 1))))

;; The dates a span shows that holds AT, counted back from END, on TODAY.
(define (shown span at end today)
  (call-with-values (lambda () (span-bounds span at end (date 2000 1 1) today)) dates))

;; The dates of the newest span on TODAY and of the N before it.
(define (back span today n)
  (let loop ([at today] [n n] [out '()])
    (let-values ([(from to) (span-bounds span at #f (date 2000 1 1) today)])
      (let ([out (cons (dates from to) out)])
        (if (= n 0) (reverse out) (loop (- from 1) (- n 1) out))))))

(test "on 1 January the newest span of each kind is whole and ends that day"
  (define today (date 2027 1 1))
  (define (newest span) (shown span today #f today))
  (check-equal? '("2026-12-26" "2027-01-01") (newest 'week))
  (check-equal? '("2026-12-02" "2027-01-01") (newest 'month))
  (check-equal? '("2026-01-02" "2027-01-01") (newest 'year))
  (check-equal? '("2022-01-02" "2027-01-01") (newest 'five))
  (check-equal? '("2000-01-01" "2027-12-31") (newest 'all))
  (let-values ([(from to) (span-bounds 'year today #f today today)])
    (check-equal? "2 Jan 2026 – 1 Jan 2027" (span-label 'year from to)))
  (check-equal? "2 Mar – 1 Apr 2027" (span-label 'month (date 2027 3 2) (date 2027 4 2))))

(test "weeks are counted back from today even in a calendar year"
  (define today (date 2027 1 1))
  (check-equal? (shown 'week (date 2025 6 1) #f today) (shown 'week (date 2025 6 1) (date 2025 12 31) today)))

(test "spans that end on or beside 29 February follow one another with no day between"
  (define today (date 2028 2 29))
  (check-equal? '(("2027-03-01" "2028-02-29") ("2026-03-01" "2027-02-28") ("2025-03-01" "2026-02-28")) (back 'year today 2))
  (check-equal? '(("2023-03-01" "2028-02-29") ("2018-03-01" "2023-02-28")) (back 'five today 1))
  (check-equal? '("2028-02-29" "2029-02-28") (shown 'year (date 2028 2 29) #f (date 2029 2 28))))

(test "a month back from the 31st has 31 days, and the ones before it do not drift"
  (define today (date 2027 3 31))
  (check-equal? '(("2027-03-01" "2027-03-31") ("2027-02-01" "2027-02-28") ("2027-01-01" "2027-01-31")) (back 'month today 2))
  (check-equal? (list (date 2027 2 28) (date 2026 11 30) (date 2028 2 29))
    (list (months-before today 1) (months-before today 4) (months-before today -11)))
  (check-equal? '("2026-12-29" "2027-01-28") (shown 'month (date 2027 1 28) #f (date 2027 2 28))))

(test "the spans counted back from 31 December are the calendar's"
  (define today (date 2027 1 1))
  (define end (date 2025 12 31))
  (check-equal? '("2025-01-01" "2025-12-31") (shown 'year (date 2025 1 1) end today))
  (check-equal? '("2025-06-01" "2025-06-30") (shown 'month (date 2025 6 15) end today))
  (check-equal? '("2021-01-01" "2025-12-31") (shown 'five (date 2025 6 15) end today))
  (check-equal? '("2027-01-01" "2027-12-31") (shown 'year today (date 2027 12 31) today)))

(test "stepping goes by whole spans, stops at the first day there is and never passes today"
  (define first (date 2025 1 15))
  (define today (date 2027 3 31))
  (define (step span at way end) (span-step span at way end first today))
  (check-equal? (cons (date 2027 2 28) #f) (step 'month today -1 #f))
  (check-equal? #f (step 'month today 1 #f))
  (check-equal? (cons (date 2027 2 1) #f) (step 'month (date 2027 1 5) 1 #f))
  (check-equal? '(#f . #f) (step 'month (date 2027 2 28) 1 #f))
  (check-equal? #f (step 'year (date 2025 3 1) -1 #f))
  (check-equal? #f (step 'all today -1 #f))
  (let ([end (date 2025 12 31)])
    (check-equal? (cons (date 2026 1 1) end) (step 'year (date 2025 1 1) 1 end))
    ;; The calendar year after 2026 has hardly begun.
    (check-equal? '(#f . #f) (step 'year (date 2026 1 1) 1 end))
    (check-equal? #f (step 'year (date 2027 1 1) 1 (date 2027 12 31)))
    (check-equal? (cons (date 2026 12 31) (date 2027 12 31)) (step 'year (date 2027 1 1) -1 (date 2027 12 31)))))

(test "the words along a span are of the months and years that begin inside it"
  (define (words span from to few?) (map cdr (span-ticks span from to few?)))
  (check-equal? '("Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec")
    (words 'year (date 2026 1 2) (date 2027 1 2) #f))
  (check-equal? '("2023" "2024" "2025" "2026") (words 'five (date 2022 1 2) (date 2027 1 2) #f))
  (check-equal? '("8 Dec" "15 Dec" "22 Dec" "1 Jan") (words 'month (date 2026 12 6) (date 2027 1 6) #f))
  (check-equal? '("22" "Mar" "8" "15") (words 'month (date 2027 2 18) (date 2027 3 18) #t)))

(test "a day begins at this computer's midnight on both sides of a change of the clocks"
  (define (ms day hours) (+ (* day ms-a-day) (* hours 3600000)))
  (putenv "TZ" "America/Los_Angeles")
  ;; The clocks go forward on 14 March 2027 and back on 7 November.
  (check-equal? (list (date 2027 3 13) (date 2027 3 14)) (list (day-at (ms (date 2027 3 14) 15/2)) (day-at (ms (date 2027 3 14) 17/2))))
  (check-equal? (list (date 2027 3 14) (date 2027 3 15)) (list (day-at (ms (date 2027 3 15) 13/2)) (day-at (ms (date 2027 3 15) 15/2))))
  (check-equal? (list (date 2027 11 6) (date 2027 11 7)) (list (day-at (ms (date 2027 11 7) 13/2)) (day-at (ms (date 2027 11 7) 15/2))))
  (check-equal? (list (date 2027 11 7) (date 2027 11 8)) (list (day-at (ms (date 2027 11 8) 15/2)) (day-at (ms (date 2027 11 8) 17/2)))))

(test "a mark is a day up to a year and a week beyond, its figure the week's mean"
  (let ([points (points-of-days steps (map (lambda (i) (day-row (+ (date 2025 1 1) i) 1 (+ 100 i) #f #f #f #f #f)) (iota 10)))])
    (check-equal? 10 (length (marks points 'year)))
    (check-equal? '(103. 108.) (map mark-value (marks points 'all)))))

(test "an average is over the days that have data, and there is none where they are too few"
  (let* ([points (points-of-days steps (map (lambda (i) (day-row (+ (date 2025 1 1) i) 1 (* 10 i) #f #f #f #f #f)) '(0 1 2 30)))]
         [marks (marks points 'year)])
    (check-equal? '(10. 10. 10. #f) (moving-average marks 7))))

(test "a graph of blood pressure reaches down to the lower number"
  (let* ([marks (marks (points-of-days pressure (list (day-row (date 2025 1 1) 1 #f 120 120 120 80 #f))) 'year)])
    (let-values ([(low high) (value-scale pressure marks #f)])
      (check (< low 80))
      (check (> high 120)))))

(test "an hour of a count is the mean of its days, each from the one app that has most"
  ;; Day, hour, app, count, sum, low, high, mean and second mean.
  (let ([means (hour-means steps (list (vector 1 8 0 1 100 #f #f #f 0) (vector 1 8 1 1 40 #f #f #f 0)
                                   (vector 2 8 0 1 300 #f #f #f 0)))])
    (check-equal? 200. (inexact (list-ref means 8)))
    (check-equal? 0. (inexact (list-ref means 9)))))

(test "the hours of a day of blood pressure have both numbers"
  ;; Day, hour, app, count, sum, low, high, mean and second mean.
  (let ([marks (hour-marks pressure (list (vector 1 8 0 1 120 120 120 120 80) (vector 1 8 1 3 390 125 135 130 90)) 1)])
    (check-equal? '((127.5 87.5)) (map (lambda (m) (list (inexact (mark-value m)) (inexact (mark-second m)))) marks))
    (check-equal? '(#f) (map mark-second (hour-marks heart (list (vector 1 8 0 2 120 55 65 60 30)) 1)))
    (let-values ([(low high) (value-scale pressure marks #f)])
      (check (< low 87.5)))
    (check (not (string=? "" (band-path marks 0 200))))))

(test "a line breaks where nothing was measured for long"
  (let* ([points (points-of-days weight (map (lambda (d) (day-row d 1 #f 70 70 70 #f #f))
                                          (list (date 2025 1 1) (date 2025 1 2) (date 2025 6 1))))]
         [marks (marks points 'year)]
         [path (line-path marks 0 200 30)])
    (check-equal? 2 (length (filter (lambda (c) (char=? c #\M)) (string->list path))))))

(test "only blood pressure has a second figure: a bucket's counts its samples"
  (define (second-of measure)
    (point-second (car (points-of-days measure (list (day-row 1 1 #f 60 90 72 120 #f))))))
  (check-equal? #f (second-of heart))
  (check-equal? #f (second-of steps))
  (check-equal? 120. (second-of pressure)))

(test "a graph of values below zero reaches down to them"
  (let ([marks (marks (points-of-days skin (map (lambda (d v) (day-row (+ (date 2025 1 1) d) 1 #f v v v #f #f))
                                             '(0 1 2) '(-0.4 -0.8 -0.2)))
                 'year)])
    (let-values ([(low high) (value-scale skin marks #f)])
      (check (< low -0.8))
      (check (> high -0.2)))))

(test "a night asleep is taken over a longer one only in bed, and one with stages over both"
  (define (asleep-on records) (point-value (car (points-of-nights records))))
  (check-equal? 6.5 (asleep-on (list (night-record 2 1 '("in_bed" 9)) (night-record 2 2 '("sleeping" 6.5)))))
  (check-equal? 6. (asleep-on (list (night-record 2 1 '("deep" 6)) (night-record 2 2 '("sleeping" 8))))))

(test "today counts to no average of a week or of a line, unless it is all there is"
  (define monday (date 2025 3 10))
  (define points (count-days steps monday '(100 200 6)))
  (define (week today)
    (map mark-value (marks-of points 'all monday (+ monday 7) today)))
  (check-equal? '(150.) (week (+ monday 2)))
  (check-equal? '(6.) (map mark-value (marks-of (count-days steps monday '(6)) 'all monday (+ monday 7) monday)))
  (let ([days (marks-of points 'year (date 2025 1 1) (date 2026 1 1) (+ monday 2))])
    (check-equal? '(150. 150. 150.) (moving-average days 5))))

(test "the labels of an axis are all in thousands or none is"
  (check-equal? '("5k" "10k" "15k") (level-texts '(5000 10000 15000) 0))
  (check-equal? '("2.5k" "5k" "7.5k" "10k") (level-texts '(2500 5000 7500 10000) 0))
  (check-equal? '("2,500" "5,000") (level-texts '(2500 5000) 0))
  (check-equal? '("0.25" "0.5") (level-texts '(1/4 1/2) 0)))

(test "a mark no line reaches has its dot apart from the dots on a line"
  (let ([marks (marks (points-of-days weight (map (lambda (d) (day-row d 1 #f 70 70 70 #f #f))
                                               (list (date 2025 1 1) (date 2025 1 2) (date 2025 6 1))))
                 'year)])
    (define (dots path) (length (filter (lambda (c) (char=? c #\M)) (string->list path))))
    (let-values ([(joined lone) (dot-paths marks 0 200 30 #t)])
      (check-equal? '(2 1) (list (dots joined) (dots lone))))))
