(library (health series)
  (export make-point point? point-day point-value point-low point-high point-second point-night
          make-night night-bed night-length night-stages night-segments night-asleep
          points-of-days points-of-nights finished level-texts
          spans span-bounds span-label span-step span-ticks date-text weekday-name
          make-mark mark-day mark-x mark-width mark-value mark-low mark-high mark-second mark-week? mark-nights mark-open?
          marks-of hour-marks between mean quantile largest smallest nice-levels value-scale moving-average
          weekday-means hour-means)
  (import (chezscheme) (health days) (health measures))

  ;; A day's figure, in the unit it is shown in. NIGHT is what a night is
  ;; drawn from.
  (define-record-type point
    (sealed #t)
    (fields day value low high second night))

  ;; BED is in hours after the noon before the night's day, by its own
  ;; clock, LENGTH in hours, STAGES pairs of a stage and its hours, and
  ;; SEGMENTS lists of a stage and the minutes from bed it began and ended.
  (define-record-type night
    (sealed #t)
    (fields bed length stages segments))

  (define (mean numbers)
    (and (pair? numbers) (/ (fold-left + 0 numbers) (length numbers))))

  (define (largest numbers) (and (pair? numbers) (fold-left max (car numbers) (cdr numbers))))
  (define (smallest numbers) (and (pair? numbers) (fold-left min (car numbers) (cdr numbers))))

  (define (quantile numbers q)
    "The number SHARE Q of NUMBERS, in order, are under."
    (let ([sorted (list->vector (list-sort < numbers))])
      (vector-ref sorted (exact (round (* q (- (vector-length sorted) 1)))))))

  ;; A day's vector as the store gives it: day, count, largest sum of one
  ;; app, lowest, highest, mean, second mean and the phone's total. Only
  ;; blood pressure has a second figure to show: that of a bucket counts its
  ;; samples.
  (define (points-of-days measure days)
    (let ([shown (lambda (v) (and v (inexact (convert measure v))))])
      (let loop ([days days] [out '()])
        (if (null? days)
            (reverse out)
            (let* ([d (car days)]
                   [value (if (measure-counted? measure)
                              (or (vector-ref d 7) (vector-ref d 2) (vector-ref d 1))
                              (vector-ref d 5))])
              (loop (cdr days)
                (if value
                    (cons (make-point (vector-ref d 0) (shown value)
                            (and (not (measure-counted? measure)) (shown (vector-ref d 3)))
                            (and (not (measure-counted? measure)) (shown (vector-ref d 4)))
                            (and (string=? (measure-name measure) "blood_pressure") (shown (vector-ref d 6)))
                            #f)
                      out)
                    out)))))))

  (define %asleep-stages '("deep" "light" "rem" "sleeping" "asleep" "asleep_unspecified" "core"))

  (define (%stage name)
    (let ([name (string-downcase (or name "sleeping"))])
      (cond
        [(member name '("awake" "awake_in_bed" "out_of_bed")) "awake"]
        [(member name '("light" "core")) "light"]
        [(member name '("deep" "rem" "in_bed")) name]
        [else "sleeping"])))

  (define (night-asleep night)
    (let ([asleep (fold-left (lambda (sum stage) (if (member (car stage) '("deep" "light" "rem" "sleeping")) (+ sum (cdr stage)) sum))
                    0 (night-stages night))])
      (if (> asleep 0)
          asleep
          (cond [(assoc "in_bed" (night-stages night)) => cdr] [else (night-length night)]))))

  (define (%night-of record stages)
    ;; STAGES are the records of one app's stages.
    (let* ([real (let ([kept (remp (lambda (s) (string=? (%stage (vector-ref s 6)) "in_bed")) stages)])
                   (if (null? kept) stages kept))]
           [offset (vector-ref record 3)]
           [starts (if (pair? real) (map (lambda (s) (vector-ref s 1)) real) (list (vector-ref record 1)))]
           [ends (if (pair? real)
                     (map (lambda (s) (or (vector-ref s 2) (vector-ref s 1))) real)
                     (list (or (vector-ref record 2) (vector-ref record 1))))]
           [start (smallest starts)]
           [end (largest ends)]
           [hours (lambda (ms) (/ ms 3600000.0))]
           [clock (mod (+ start offset (* 12 3600000)) ms-a-day)]
           [sums (make-hashtable string-hash string=?)])
      (for-each (lambda (s)
                  (hashtable-update! sums (%stage (vector-ref s 6))
                    (lambda (t) (+ t (hours (- (or (vector-ref s 2) (vector-ref s 1)) (vector-ref s 1))))) 0))
        real)
      (let ([stages (vector->list (hashtable-keys sums))])
        (make-night (hours clock) (hours (- end start))
          (if (null? real)
              (let ([number (vector-ref record 4)]) (list (cons "sleeping" (if number (/ number 3600.0) (hours (- end start))))))
              (map (lambda (name) (cons name (hashtable-ref sums name 0))) stages))
          (list-sort (lambda (a b) (< (cadr a) (cadr b)))
            (map (lambda (s)
                   (list (%stage (vector-ref s 6)) (/ (- (vector-ref s 1) start) 60000.0)
                     (/ (- (or (vector-ref s 2) (vector-ref s 1)) start) 60000.0)))
              real))))))

  (define (%staged? night)
    (exists (lambda (s) (member (car s) '("deep" "rem"))) (night-stages night)))

  (define (%asleep-kind night)
    (cond
      [(%staged? night) 2]
      [(for-all (lambda (s) (string=? (car s) "in_bed")) (night-stages night)) 0]
      [else 1]))

  ;; Several apps may record one night, and its naps: a day has the one
  ;; night of one app, one with stages first, then one asleep over one only
  ;; in bed, then the longest.
  (define (points-of-nights records)
    (let ([best (make-eqv-hashtable)])
      (for-each
        (lambda (record)
          (let ([by-app (make-hashtable equal-hash equal?)])
            (for-each (lambda (s) (hashtable-update! by-app (vector-ref s 7) (lambda (all) (cons s all)) '()))
              (vector-ref record 9))
            (for-each
              (lambda (stages)
                (let* ([night (%night-of record stages)]
                       [rank (cons (%asleep-kind night) (night-asleep night))]
                       [day (vector-ref record 0)]
                       [held (hashtable-ref best day #f)])
                  (when (or (not held) (> (car rank) (car (car held)))
                            (and (= (car rank) (car (car held))) (> (cdr rank) (cdr (car held)))))
                    (hashtable-set! best day (cons rank night)))))
              (if (= (hashtable-size by-app) 0)
                  (list '())
                  (vector->list (let-values ([(keys values) (hashtable-entries by-app)]) values))))))
        records)
      (map (lambda (day)
             (let* ([night (cdr (hashtable-ref best day #f))])
               (make-point day (night-asleep night) #f #f #f night)))
        (list-sort < (vector->list (hashtable-keys best))))))

  (define spans '((day "d" "Day") (week "w" "Week") (month "m" "Month") (year "y" "Year") (five "5" "5 years") (all "a" "All")))

  (define %months '#("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))
  (define %full-months '#("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))
  (define %weekdays '#("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"))

  (define (month-name day) (let-values ([(y m d) (day-parts day)]) (vector-ref %months (- m 1))))
  (define (weekday-name day) (vector-ref %weekdays (weekday day)))

  (define (date-text day form)
    "DAY in words: as \"day\" 3 Mar, \"year\" 3 Mar 2025, \"week\" Mon, 3 Mar 2025, \"month\" Mar 2025."
    (let-values ([(y m d) (day-parts day)])
      (let ([month (vector-ref %months (- m 1))])
        (case form
          [(day) (format "~a ~a" d month)]
          [(year) (format "~a ~a ~a" d month y)]
          [(week) (format "~a, ~a ~a ~a" (weekday-name day) d month y)]
          [(month) (format "~a ~a" month y)]
          [(full) (format "~a, ~a ~a ~a"
                    (vector-ref '#("Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday" "Sunday") (weekday day))
                    d (vector-ref %full-months (- m 1)) y)]
          [else (assertion-violation 'health/series:date-text "not a form" form)]))))

  ;; A week, a month, a year and five years are counted back from a day, so
  ;; the newest of each is whole and ends on it.
  (define (%span-end span end k)
    "The last day of the SPAN that is K of them before the one that ends on END."
    (case span
      [(week) (- end (* 7 k))]
      [(month) (months-before end k)]
      [(year) (months-before end (* 12 k))]
      [else (months-before end (* 60 k))]))

  (define (%spans-back span end at)
    "How many of SPAN before the one that ends on END the one that holds AT is."
    (let loop ([k (div (- end at) (case span [(week) 7] [(month) 31] [(year) 366] [else 1827]))])
      (cond
        [(> at (%span-end span end k)) (loop (- k 1))]
        [(<= at (%span-end span end (+ k 1))) (loop (+ k 1))]
        [else k])))

  (define (span-bounds span at end first today)
    "The first day of the SPAN that holds the day AT, and the day after its last. Spans are counted back from the day END, or from TODAY where it is #f. FIRST is the first day there is anything of."
    (case span
      [(day) (values at (+ at 1))]
      [(week month year five)
       ;; Weeks counted back from the end of a year would end on whatever
       ;; weekday that was.
       (let* ([end (if (eq? span 'week) today (or end today))] [k (%spans-back span end at)])
         (values (+ (%span-end span end (+ k 1)) 1) (+ (%span-end span end k) 1)))]
      [(all) (values (year-start (day-year (or first today))) (year-start (+ (day-year today) 1)))]
      [else (assertion-violation 'health/series:span-bounds "not a span" span)]))

  (define (span-label span from to)
    (case span
      [(day) (date-text from 'full)]
      [(all) (format "~a – ~a" (day-year from) (day-year (- to 1)))]
      [else (let ([last (- to 1)])
              (format "~a – ~a" (date-text from (if (= (day-year from) (day-year last)) 'day 'year)) (date-text last 'year)))]))

  (define (span-step span at way end first today)
    "Where the SPAN before AT's is, or the one after it, as WAY is -1 or 1: a pair of a day in it and the day its spans are counted back from, each #f for the newest; or #f when there is none."
    (and (not (eq? span 'all))
         (let-values ([(from to) (span-bounds span at end first today)])
           (cond
             [(< way 0) (and (> from first) (cons (- from 1) end))]
             [(> to today) #f]
             [else
              (let-values ([(next-from next-to) (span-bounds span to end first today)])
                (if (> next-to today) '(#f . #f) (cons to end)))]))))

  (define (span-ticks span from to few?)
    "The places of the marks along SPAN from FROM to TO, as pairs of a share of the way and a word, fewer where FEW?."
    (let* ([share (lambda (day) (/ (- day from) (- to from)))]
           ;; The days from FROM to TO that WANTED? takes, with their words.
           ;; One so near the end has no room for its word.
           [days-where (lambda (wanted? word)
                 (map (lambda (day) (cons (share day) (word day)))
                   (filter (lambda (day) (and (<= (share day) (if few? 0.92 0.96)) (wanted? day)))
                     (map (lambda (i) (+ from i)) (iota (- to from))))))]
           [day-of-month (lambda (day) (let-values ([(y m d) (day-parts day)]) d))])
      (case span
        [(day)
         (map (lambda (h) (cons (/ h 24) (format "~2,'0d:00" h))) (if few? '(0 6 12 18) '(0 3 6 9 12 15 18 21)))]
        [(week)
         (map (lambda (i)
                (cons (/ i 7) (if few? (weekday-name (+ from i)) (format "~a ~a" (weekday-name (+ from i)) (date-text (+ from i) 'day)))))
           (iota 7))]
        [(month)
         (days-where (lambda (day) (memv (day-of-month day) '(1 8 15 22)))
           (lambda (day)
             (cond
               [(not few?) (date-text day 'day)]
               [(= (day-of-month day) 1) (month-name day)]
               [else (number->string (day-of-month day))])))]
        [(year)
         (days-where (lambda (day) (= (day-of-month day) 1))
           (lambda (day) (if few? (substring (month-name day) 0 1) (month-name day))))]
        [(five)
         (days-where (lambda (day) (= day (year-start (day-year day))))
           (lambda (day) (number->string (day-year day))))]
        [else
         (let* ([first (day-year from)] [n (- (day-year to) first)] [step (max 1 (div (+ n (if few? 4 19)) (if few? 5 20)))])
           (map (lambda (i) (let ([y (+ first (* i step))]) (cons (share (year-start y)) (number->string y))))
             (iota (div (+ n step -1) step))))])))

  (define (between points from to)
    "The POINTS of the days from FROM up to TO."
    (filter (lambda (p) (and (>= (point-day p) from) (< (point-day p) to))) points))

  ;; Today is not over, so it is left out of an average unless it is all
  ;; there is.
  (define (finished points today)
    "Those of POINTS from before TODAY, or all of them where there is none."
    (let ([done (remp (lambda (p) (>= (point-day p) today)) points)])
      (if (null? done) points done)))

  ;; A mark is what a graph draws at one place: one a day, or one a week.
  ;; OPEN? is of one that holds nothing but what is not over.
  (define-record-type mark
    (sealed #t)
    (fields day x width value low high second week? nights open?))

  (define (marks-of points span from to today)
    "The marks of POINTS from FROM to TO over SPAN: one a day up to a year, one a week beyond. TODAY counts to the mean of a week only where the week has nothing else."
    (let* ([inside (between points from to)]
           [length (- to from)]
           [week? (and (memq span '(five all)) #t)])
      (if (not week?)
          (map (lambda (p)
                 (make-mark (point-day p) (/ (- (point-day p) from) length) (/ 1 length) (point-value p) (point-low p)
                   (point-high p) (point-second p) #f (if (point-night p) (list (point-night p)) '()) (>= (point-day p) today)))
            inside)
          (let loop ([points inside] [out '()])
            (if (null? points)
                (reverse out)
                (let* ([start (+ from (* 7 (div (- (point-day (car points)) from) 7)))]
                       [next (let next ([rest points] [taken '()])
                               (if (and (pair? rest) (< (point-day (car rest)) (+ start 7)))
                                   (next (cdr rest) (cons (car rest) taken))
                                   (cons rest (reverse taken))))]
                       [week (cdr next)]
                       [done (finished week today)])
                  (loop (car next)
                    (cons (make-mark start (/ (- start from) length) (/ 7 length) (mean (map point-value done))
                            (smallest (filter values (map point-low week)))
                            (largest (filter values (map point-high week)))
                            (mean (filter values (map point-second done))) #t
                            (filter values (map point-night done))
                            (>= (point-day (car done)) today))
                      out))))))))

  (define (nice-levels high low)
    "Round values from LOW's to the first at or above HIGH, about four steps apart."
    (let* ([raw (let ([r (/ (- high low) 4)]) (if (> r 0) r 1))]
           [ten (expt 10 (exact (floor (log raw 10))))]
           [step (or (find (lambda (step) (>= step raw)) (map (lambda (k) (* k ten)) '(1 2 5/2 5 10))) (* 10 ten))]
           [from (if (= low 0) 0 (* step (floor (/ (rationalize (inexact->exact low) 1/1000000) step))))])
      (let loop ([v from] [out '()])
        (if (>= v (- high 1/1000000))
            (reverse (cons v out))
            (loop (+ v step) (cons v out))))))

  (define (level-texts levels places)
    "The LEVELS of one axis as text, PLACES being those of its measure, all in thousands where any reaches ten thousand."
    (let ([thousands? (exists (lambda (l) (>= (abs l) 10000)) levels)])
      (map (lambda (l)
             (let* ([v (if (and thousands? (not (= l 0))) (/ l 1000) l)]
                    [places (if thousands? 1 places)])
               ;; A level a quarter of the way up must not read as a fifth.
               (string-append
                 (number-text v (cond [(integer? v) 0] [(integer? (* 10 v)) (max places 1)] [else (max places 2)]))
                 (if (and thousands? (not (= l 0))) "k" ""))))
        levels)))

  (define (value-scale measure marks small?)
    "The values at the foot and the top of a graph of MARKS: from zero for what is counted, else around what was measured. A small graph leaves the rarest peaks of a count to its edge."
    (cond
      [(null? marks) (values 0 1)]
      [(measure-counted? measure)
       (let* ([all (map mark-value marks)]
              [top (if small? (* 1.08 (quantile all 0.985)) (largest all))])
         (values 0 (if (> top 0) top 1)))]
      [else
       (let* ([wide? (and (measure-peaks? measure)
                          (exists (lambda (m) (or (mark-second m) (and (mark-high m) (> (mark-high m) (mark-low m))))) marks))]
              [lows (map (lambda (m) (if wide? (or (mark-second m) (mark-low m) (mark-value m)) (mark-value m))) marks)]
              [highs (map (lambda (m) (if wide? (or (mark-high m) (mark-value m)) (mark-value m))) marks)]
              [low (smallest lows)] [high (largest highs)]
              [pad (let ([p (* 0.12 (- high low))]) (if (> p 0) p (let ([q (* 0.02 (abs high))]) (if (> q 0) q 1))))])
         (values (if (< low 0) (- low pad) (max 0 (- low pad))) (+ high pad)))]))

  (define (moving-average marks days)
    "For each of MARKS, the mean of those within DAYS about it, weeks where they are weeks, or #f where too few are. An open mark counts to none."
    (let* ([all (list->vector (remp mark-open? marks))] [n (vector-length all)])
      (map (lambda (m)
             (let* ([half (/ (* days (if (mark-week? m) 7 1)) 2)]
                    [near (let loop ([i 0] [out '()])
                            (if (= i n)
                                out
                                (let ([o (vector-ref all i)])
                                  (loop (+ i 1) (if (<= (abs (- (mark-day o) (mark-day m))) half) (cons (mark-value o) out) out)))))])
               (and (>= (length near) (* days 0.4)) (mean near))))
        marks)))

  (define (weekday-means points)
    "The mean value of POINTS for each day of the week from Monday, or #f for a day there is none of."
    (let ([sums (make-vector 7 0)] [counts (make-vector 7 0)])
      (for-each (lambda (p)
                  (let ([w (weekday (point-day p))])
                    (vector-set! sums w (+ (vector-ref sums w) (point-value p)))
                    (vector-set! counts w (+ (vector-ref counts w) 1))))
        points)
      (map (lambda (i) (and (> (vector-ref counts i) 0) (/ (vector-ref sums i) (vector-ref counts i)))) (iota 7))))

  ;; An hour's vector as the store gives it: day, hour, app, count, sum,
  ;; low, high, mean and second mean. A count is added up from the app that
  ;; has the most that day, and a measure averaged over all.
  (define (hour-marks measure rows day)
    "A mark for each hour of DAY that ROWS, its hours, have anything of."
    (let ([sums (make-eqv-hashtable)]
          [counted? (measure-counted? measure)]
          [pressure? (string=? (measure-name measure) "blood_pressure")])
      (for-each (lambda (h)
                  (hashtable-update! sums (vector-ref h 2) (lambda (t) (+ t (or (vector-ref h 4) (vector-ref h 3)))) 0))
        rows)
      (let* ([apps (vector->list (hashtable-keys sums))]
             ;; Two apps count the same steps, so a count takes its hours from
             ;; the one app that has most.
             [chosen (and (pair? apps)
                          (fold-left (lambda (best app) (if (> (hashtable-ref sums app 0) (hashtable-ref sums best 0)) app best))
                            (car apps) apps))]
             [averaged (lambda (of k)
                         (let ([measured (filter (lambda (h) (vector-ref h k)) of)])
                           (and (pair? measured)
                                (convert measure
                                  (/ (fold-left (lambda (t h) (+ t (* (vector-ref h k) (vector-ref h 3)))) 0 measured)
                                     (fold-left (lambda (t h) (+ t (vector-ref h 3))) 0 measured))))))]
             [extreme (lambda (of k best)
                        (let ([all (filter values (map (lambda (h) (vector-ref h k)) of))])
                          (and (pair? all) (convert measure (best all)))))])
        (filter values
          (map (lambda (hour)
                 (let ([of (filter (lambda (h) (and (= (vector-ref h 1) hour) (or (not counted?) (equal? (vector-ref h 2) chosen))))
                             rows)])
                   (and (pair? of)
                        (let ([value (if counted?
                                         (convert measure (fold-left (lambda (t h) (+ t (or (vector-ref h 4) (vector-ref h 3)))) 0 of))
                                         (averaged of 7))])
                          (and value
                               (make-mark (+ day hour) (/ hour 24) (/ 1 24) value
                                 (and (not counted?) (extreme of 5 smallest))
                                 (and (not counted?) (extreme of 6 largest))
                                 (and pressure? (averaged of 8))
                                 #f '() #f))))))
            (iota 24))))))

  (define (hour-means measure hours)
    "The mean value of HOURS, converted, for each hour of the day, per day where the measure is counted; #f for an hour with none."
    (let ([sums (make-vector 24 0)] [counts (make-vector 24 0)] [chosen (make-eqv-hashtable)] [counted? (measure-counted? measure)])
      (when counted?
        (let ([totals (make-hashtable equal-hash equal?)])
          (for-each (lambda (h)
                      (hashtable-update! totals (cons (vector-ref h 0) (vector-ref h 2))
                        (lambda (t) (+ t (or (vector-ref h 4) (vector-ref h 3)))) 0))
            hours)
          (let-values ([(keys values) (hashtable-entries totals)])
            (vector-for-each
              (lambda (key total)
                (let ([held (hashtable-ref chosen (car key) #f)])
                  (when (or (not held) (> total (cdr held)))
                    (hashtable-set! chosen (car key) (cons (cdr key) total)))))
              keys values))))
      (for-each
        (lambda (h)
          (when (or (not counted?) (equal? (car (hashtable-ref chosen (vector-ref h 0) '(#f . 0))) (vector-ref h 2)))
            (let ([hour (vector-ref h 1)])
              (cond
                [counted?
                 (vector-set! sums hour (+ (vector-ref sums hour) (convert measure (or (vector-ref h 4) (vector-ref h 3)))))]
                [(vector-ref h 7)
                 (vector-set! sums hour (+ (vector-ref sums hour) (* (convert measure (vector-ref h 7)) (vector-ref h 3))))
                 (vector-set! counts hour (+ (vector-ref counts hour) (vector-ref h 3)))]))))
        hours)
      (let ([days (if counted? (hashtable-size chosen) 1)])
        (map (lambda (i)
               (if counted?
                   (and (> days 0) (/ (vector-ref sums i) days))
                   (and (> (vector-ref counts i) 0) (/ (vector-ref sums i) (vector-ref counts i)))))
          (iota 24))))))
