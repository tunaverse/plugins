(library (training figures)
  (export summary-version summarize make-summary summary?
          summary-work summary-heart20 summary-heart5 summary-reaches
          summary-heart-low summary-heart-seconds reach-windows
          date->day day->date civil->day week-start weekdays quarter
          power-load heart-load pace-load effort-load critical-rate fitness-and-fatigue
          estimate-power estimate-heart
          default-resting-heart-rate least-highest-heart-rate least-threshold-share)
  (import (chezscheme))

  ;; Raised whenever summarize gives another result for the same samples.
  (define summary-version 2)

  ;; GoldenCheetah's default for a new athlete.
  (define default-resting-heart-rate 60.0)
  ;; A history of easy workouts shows neither the highest heart rate nor a
  ;; threshold, and a threshold taken from them would make every walk as
  ;; hard as a race. About the highest heart rate of a 40-year-old.
  (define least-highest-heart-rate 180.0)
  (define least-threshold-share 0.8)

  (define (estimate-heart best20) (* 0.98 best20))

  (define (known? x) (not (flnan? x)))

  ;; The durations whose best distances and best work critical speed and
  ;; critical power are fitted to.
  (define reach-windows '(180 360 720 1200))

  ;; WORK is the most joules in each of reach-windows, or #f.
  (define-record-type summary
    (sealed #t)
    (fields work heart20 heart5 reaches heart-low heart-seconds))

  ;; 95% of the best 20 minutes, or more where shorter efforts say so: the
  ;; critical power of the fit over the best 3 and 6, or 3, 6 and 12 minutes,
  ;; held to 95% of the longest of them. The fit takes each point for an
  ;; all-out effort, which the points of one evenly ridden effort are not, so
  ;; without that bound such an effort would be its own threshold. The fits
  ;; are apart because a longer effort ridden easily lowers the slope, and the
  ;; highest estimate is kept, as Intervals.icu keeps the effort that gives
  ;; the highest FTP.
  (define (estimate-power work)
    (let ([points (filter cdr (map cons reach-windows work))])
      (define (held seconds)
        (let ([p (assv seconds points)]) (and p (* 0.95 (/ (cdr p) seconds)))))
      (define (fitted to)
        (let ([most (held to)] [fit (critical-rate (filter (lambda (p) (<= (car p) to)) points))])
          (and most fit (min most fit))))
      (let ([all (filter values (list (held 1200) (fitted 360) (fitted 720)))])
        (and (pair? all) (apply max all)))))

  (define (stretch-at stretch i) (if stretch (flvector-ref stretch i) 0.0))

  ;; The sum of V over time to each sample, a value holding until the next
  ;; sample of its stretch; a gap between stretches and an unknown value add
  ;; nothing.
  (define (running-sums time stretch v)
    (let* ([n (flvector-length time)] [sums (make-flvector n 0.0)] [covered (make-flvector n 0.0)])
      (do ([i 1 (fx+ i 1)]) ((fx>= i n) (values sums covered))
        (let* ([a (fx- i 1)]
               [x (flvector-ref v a)]
               [dt (if (and (known? x) (fl= (stretch-at stretch a) (stretch-at stretch i)))
                       (fl- (flvector-ref time i) (flvector-ref time a))
                       0.0)])
          (flvector-set! sums i (fl+ (flvector-ref sums a) (if (fl> dt 0.0) (fl* x dt) 0.0)))
          (flvector-set! covered i (fl+ (flvector-ref covered a) dt))))))

  ;; The value of the running sum SUMS at time T, read on a straight line;
  ;; J is at or before the sample before T.
  (define (at-time time sums t j)
    (let loop ([j j])
      (cond
        [(fl< (flvector-ref time (fx+ j 1)) t) (loop (fx+ j 1))]
        [else
         (let ([t0 (flvector-ref time j)] [t1 (flvector-ref time (fx+ j 1))])
           (values (if (fl= t1 t0)
                       (flvector-ref sums j)
                       (fl+ (flvector-ref sums j)
                            (fl* (fl- (flvector-ref sums (fx+ j 1)) (flvector-ref sums j))
                                 (fl/ (fl- t t0) (fl- t1 t0)))))
             j))])))

  ;; The greatest (PICK sum-gained covered-gained) over windows of SECONDS that
  ;; end at a sample, or #f.
  (define (best time sums covered seconds pick)
    (let ([n (flvector-length time)] [span (inexact seconds)])
      (let loop ([i 1] [j 0] [k 0] [most #f])
        (if (fx>= i n)
            most
            (let ([from (fl- (flvector-ref time i) span)])
              (if (fl< from (flvector-ref time 0))
                  (loop (fx+ i 1) j k most)
                  (let*-values ([(s j) (at-time time sums from j)]
                                [(c k) (at-time time covered from k)])
                    (let ([v (pick (fl- (flvector-ref sums i) s) (fl- (flvector-ref covered i) c) span)])
                      (loop (fx+ i 1) j k (if (and v (or (not most) (fl> v most))) v most)))))))))) 

  ;; A window with a pause in it counts the pause as no power.
  (define (best-work time stretch power)
    (let-values ([(sums covered) (running-sums time stretch power)])
      (map (lambda (seconds) (best time sums covered seconds (lambda (s c span) (and (fl> c 0.0) s))))
        reach-windows)))

  (define (best-heart time stretch heart seconds share)
    (let-values ([(sums covered) (running-sums time stretch heart)])
      (best time sums covered seconds
        (lambda (s c span) (and (fl>= c (fl* share span)) (fl/ s c))))))

  ;; The most distance within one stretch for each window, a step faster than
  ;; FASTEST counted at FASTEST, which only a fault of the receiver exceeds.
  (define (reaches time stretch distance fastest)
    (let* ([n (flvector-length time)] [along (make-flvector n 0.0)])
      (do ([i 1 (fx+ i 1)]) ((fx>= i n))
        (let* ([a (fx- i 1)]
               [d (fl- (flvector-ref distance i) (flvector-ref distance a))]
               [dt (fl- (flvector-ref time i) (flvector-ref time a))]
               [gained (if (and (known? d) (fl> d 0.0) (fl= (stretch-at stretch a) (stretch-at stretch i)))
                           (flmin d (fl* fastest dt))
                           0.0)])
          (flvector-set! along i (fl+ (flvector-ref along a) gained))))
      (map (lambda (seconds)
             (let ([span (inexact seconds)])
               (let loop ([i 1] [j 0] [from 0] [most #f])
                 (cond
                   [(fx>= i n) most]
                   ;; A window reaches back within its stretch only.
                   [(not (fl= (stretch-at stretch i) (stretch-at stretch from))) (loop i j i most)]
                   [(fl< (fl- (flvector-ref time i) span) (flvector-ref time from)) (loop (fx+ i 1) j from most)]
                   [else
                    (let-values ([(s j) (at-time time along (fl- (flvector-ref time i) span) (fxmax j from))])
                      (let ([gained (fl- (flvector-ref along i) s)])
                        (loop (fx+ i 1) j from (if (or (not most) (fl> gained most)) gained most))))]))))
        reach-windows)))

  ;; Seconds at each whole beat a minute, from the lowest, a sample holding
  ;; half the step either side within its stretch.
  (define (heart-histogram time stretch heart)
    (let ([n (flvector-length time)] [seconds (make-vector 256 0.0)])
      (define (add! i dt)
        (let ([x (flvector-ref heart i)])
          (when (and (known? x) (fl> x 0.0) (fl< x 255.0))
            (let ([b (flonum->fixnum (flround x))])
              (vector-set! seconds b (fl+ (vector-ref seconds b) dt))))))
      (do ([i 1 (fx+ i 1)]) ((fx>= i n))
        (when (fl= (stretch-at stretch (fx- i 1)) (stretch-at stretch i))
          (let ([half (fl/ (fl- (flvector-ref time i) (flvector-ref time (fx- i 1))) 2.0)])
            (add! (fx- i 1) half)
            (add! i half))))
      (let* ([used (filter (lambda (b) (fl> (vector-ref seconds b) 0.0)) (iota 256))])
        (if (null? used)
            (values #f #f)
            (let* ([low (car used)] [out (make-flvector (fx+ 1 (fx- (car (last-pair used)) low)))])
              (do ([i 0 (fx+ i 1)]) ((fx= i (flvector-length out)))
                (flvector-set! out i (vector-ref seconds (fx+ low i))))
              (values low out))))))

  (define (none) (map (lambda (w) #f) reach-windows))

  (define (summarize time stretch distance heart power fastest)
    (if (and time (fx> (flvector-length time) 1))
        (let-values ([(low seconds) (if heart (heart-histogram time stretch heart) (values #f #f))])
          (make-summary
            (if power (best-work time stretch power) (none))
            (and heart (best-heart time stretch heart 1200 0.9))
            (and heart (best-heart time stretch heart 5 0.8))
            (if (and distance fastest) (reaches time stretch distance (inexact fastest)) (none))
            low seconds))
        (make-summary (none) #f #f (none) #f #f)))

  ;; An hour at THRESHOLD is 100.
  (define (power-load seconds watts threshold)
    (* 100 (/ seconds 3600) (expt (/ watts threshold) 2)))

  (define (pace-load seconds speed threshold exponent)
    (* 100 (/ seconds 3600) (expt (/ speed threshold) exponent)))

  ;; Banister's TRIMP at each beat a minute, as a share of an hour at
  ;; THRESHOLD; the coefficient in front, 0.64 for men and 0.86 for women,
  ;; cancels out.
  (define (heart-load low seconds resting highest threshold female?)
    (let* ([k (if female? 1.67 1.92)]
           [share (lambda (beats) (flmax 0.0 (fl/ (fl- beats resting) (fl- highest resting))))]
           [trimp (lambda (beats) (let ([x (share beats)]) (fl* x (flexp (fl* k x)))))]
           [hour (fl* 3600.0 (trimp (inexact threshold)))])
      (and (fl> hour 0.0)
           (do ([i 0 (fx+ i 1)]
                [sum 0.0 (fl+ sum (fl* (flvector-ref seconds i) (trimp (fixnum->flonum (fx+ low i)))))])
             ((fx= i (flvector-length seconds)) (fl* 100.0 (fl/ sum hour)))))))

  ;; The load an hour for each effort from 1 to 10, from Joe Friel's table
  ;; "Estimating TSS from RPE" (TrainingPeaks, 2009).
  (define effort-rates '#(20 30 40 50 60 70 80 100 120 140))

  (define (effort-load seconds effort)
    (* (/ seconds 3600) (vector-ref effort-rates (- effort 1))))

  ;; Distance = D' + critical speed × time, or work = W' + critical power ×
  ;; time, by least squares over POINTS, each (seconds . metres or joules).
  (define (critical-rate points)
    (and (fx>= (length points) 2)
         (let* ([n (length points)]
                [t (/ (apply + (map car points)) n)]
                [d (/ (apply + (map cdr points)) n)]
                [spread (apply + (map (lambda (p) (expt (- (car p) t) 2)) points))]
                [slope (and (> spread 0) (/ (apply + (map (lambda (p) (* (- (car p) t) (- (cdr p) d))) points)) spread))])
           (and slope (> slope 0) (inexact slope)))))

  ;; Exponential means of each day's load, from a fitness and fatigue of 0
  ;; before the first of LOADS, a vector of loads a day apart. Each result is a
  ;; pair of fitness and fatigue.
  (define (fitness-and-fatigue loads fitness-days fatigue-days)
    (let ([n (vector-length loads)]
          [a (- 1 (exp (/ -1 fitness-days)))]
          [b (- 1 (exp (/ -1 fatigue-days)))])
      (let ([out (make-vector n)])
        (let loop ([i 0] [fitness 0.0] [fatigue 0.0])
          (if (= i n)
              out
              (let ([fitness (+ fitness (* a (- (vector-ref loads i) fitness)))]
                    [fatigue (+ fatigue (* b (- (vector-ref loads i) fatigue)))])
                (vector-set! out i (cons (inexact fitness) (inexact fatigue)))
                (loop (+ i 1) fitness fatigue)))))))

  ;; Howard Hinnant's days from a civil date, counted from 1970-01-01.
  (define (civil->day year month day)
    (let* ([y (if (<= month 2) (- year 1) year)]
           [era (div y 400)]
           [yoe (- y (* era 400))]
           [doy (+ (div (+ (* 153 (+ month (if (> month 2) -3 9))) 2) 5) (- day 1))]
           [doe (+ (* yoe 365) (div yoe 4) (- (div yoe 100)) doy)])
      (+ (* era 146097) doe -719468)))

  (define (day->civil n)
    (let* ([z (+ n 719468)]
           [era (div z 146097)]
           [doe (- z (* era 146097))]
           [yoe (div (+ doe (- (div doe 1460)) (div doe 36524) (- (div doe 146096))) 365)]
           [doy (- doe (- (+ (* 365 yoe) (div yoe 4)) (div yoe 100)))]
           [mp (div (+ (* 5 doy) 2) 153)]
           [d (+ (- doy (div (+ (* 153 mp) 2) 5)) 1)]
           [m (if (< mp 10) (+ mp 3) (- mp 9))])
      (values (if (<= m 2) (+ yoe (* era 400) 1) (+ yoe (* era 400))) m d)))

  (define (day->date n)
    (let-values ([(y m d) (day->civil n)])
      (define (two k) (if (< k 10) (format "0~a" k) (number->string k)))
      (format "~a-~a-~a" y (two m) (two d))))

  ;; Returns the day of TEXT, a date as YYYY-MM-DD, or #f.
  (define (date->day text)
    (define (number from to)
      (let ([part (substring text from to)])
        (and (for-all char-numeric? (string->list part)) (string->number part))))
    (and (string? text) (= (string-length text) 10)
         (char=? (string-ref text 4) #\-) (char=? (string-ref text 7) #\-)
         (let ([y (number 0 4)] [m (number 5 7)] [d (number 8 10)])
           (and y m d (<= 1 m 12) (<= 1 d 31)
                (let ([n (civil->day y m d)])
                  (and (string=? text (day->date n)) n))))))

  (define weekdays '(sunday monday tuesday wednesday thursday friday saturday))

  (define (week-start day first)
    ;; Day 0, 1970-01-01, was a Thursday.
    (- day (mod (- (mod (+ day 4) 7) (- 7 (length (memq first weekdays)))) 7)))

  (define (quarter day)
    (let-values ([(y m d) (day->civil day)])
      (+ (* 4 y) (div (- m 1) 3)))))
