(library (activities figures)
  (export rules-version no-times
          derive-recordings
          derived? derived-place derived-sport derived-start derived-zone derived-name derived-device
          derived-figures derived-laps derived-series)
  (import (chezscheme))

  (define rules-version 2)

  (define no-times "no times: a route, not a workout")

  (define-record-type derived
    (sealed #t)
    (fields place sport start zone name device figures laps series))

  (define missing +nan.0)
  (define (known? x) (not (flnan? x)))

  (define longest-pause 20.0)
  (define longest-gap 60.0)
  (define moving-speed (/ 1000.0 3600.0))
  (define window 5.0)
  (define climb-step 1.0)
  (define most-window 30.0)
  ;; Noise in altitude up to this many metres is left to the step.
  (define quiet-noise 0.5)
  (define still-window 15.0)
  (define still-radius 10.0)
  (define power-window 30.0)
  (define earth-radius 6371000.0)
  ;; The year 10000, in seconds from 1970.
  (define farthest 253402300800.0)

  (define (wrong message . irritants)
    (raise (condition (make-error) (make-who-condition 'activities)
             (make-message-condition message) (make-irritants-condition irritants))))

  (define (alist? x) (and (list? x) (for-all (lambda (p) (and (pair? p) (symbol? (car p)))) x)))

  (define (check-alist x what)
    (unless (alist? x) (wrong "a value of the wrong type" what x))
    (let loop ([rest x])
      (unless (null? rest)
        (when (assq (car (car rest)) (cdr rest)) (wrong "a key is given twice" (car (car rest))))
        (loop (cdr rest)))))

  (define (finite-real? x) (and (real? x) (flfinite? (inexact x))))

  (define (check-figures x)
    (check-alist x 'figures)
    (for-each (lambda (p) (unless (real? (cdr p)) (wrong "a value of the wrong type" (car p) (cdr p)))) x))

  (define (digit c) (and (char<=? #\0 c #\9) (fx- (char->integer c) (char->integer #\0))))

  (define (zone? z)
    (and (string? z) (fx= (string-length z) 6)
         (memv (string-ref z 0) '(#\+ #\-))
         (char=? (string-ref z 3) #\:)
         (let ([a (digit (string-ref z 1))] [b (digit (string-ref z 2))]
               [c (digit (string-ref z 4))] [d (digit (string-ref z 5))])
           (and a b c d (fx< c 6)
                (fx<= (fx+ (fx* 60 (fx+ (fx* 10 a) b)) (fx+ (fx* 10 c) d)) (fx* 14 60))))))

  (define recording-keys '(sport start place zone name device figures series laps timed))

  (define (check-series x)
    (check-alist x 'series)
    (unless (assq 'time x) (wrong "a key is missing" 'time))
    (let ([length (let ([time (cdr (assq 'time x))])
                    (unless (vector? time) (wrong "a value of the wrong type" 'time time))
                    (vector-length time))])
      (for-each
        (lambda (series)
          (let ([values (cdr series)])
            (unless (vector? values) (wrong "a value of the wrong type" (car series) values))
            (unless (fx= (vector-length values) length) (wrong "series of two lengths" (car series)))
            (vector-for-each
              (lambda (v) (unless (or (not v) (real? v)) (wrong "a value of the wrong type" (car series) v)))
              values)))
        x)))

  (define (check-laps x)
    (unless (list? x) (wrong "a value of the wrong type" 'laps x))
    (for-each
      (lambda (lap)
        (check-figures lap)
        (let ([start (assq 'start lap)])
          (unless start (wrong "a key is missing" 'start))
          (unless (finite-real? (cdr start)) (wrong "a value of the wrong type" 'start (cdr start)))))
      x))

  (define (check-recording r)
    (check-alist r 'recording)
    (for-each (lambda (p) (unless (memq (car p) recording-keys) (wrong "an unknown key" (car p)))) r)
    (for-each (lambda (key) (unless (assq key r) (wrong "a key is missing" key))) '(sport start))
    (let ([check (lambda (key ok?)
                   (let ([p (assq key r)])
                     (when (and p (not (ok? (cdr p)))) (wrong "a value of the wrong type" key (cdr p)))))])
      (check 'sport symbol?)
      (check 'start finite-real?)
      (check 'place (lambda (n) (and (fixnum? n) (fx> n 0))))
      (check 'name string?)
      (check 'device string?)
      (check 'timed boolean?))
    (let ([zone (assq 'zone r)])
      (when (and zone (not (zone? (cdr zone))))
        (wrong "a zone is not +HH:MM or -HH:MM within 14 hours" (cdr zone))))
    (cond [(assq 'figures r) => (lambda (p) (check-figures (cdr p)))])
    (cond [(assq 'series r) => (lambda (p) (check-series (cdr p)))])
    (cond [(assq 'laps r) => (lambda (p) (check-laps (cdr p)))]))

  (define (field r key default) (cond [(assq key r) => cdr] [else default]))

  (define (value v) (if (and v (finite-real? v)) (inexact v) missing))

  (define (clean series)
    (let* ([names (cons 'time (remq 'time (map car series)))]
           [n (vector-length (cdr (assq 'time series)))]
           [in (map (lambda (name)
                      (let ([from (cdr (assq name series))] [to (make-flvector n)])
                        (do ([i 0 (fx+ i 1)]) ((fx= i n))
                          (flvector-set! to i (value (vector-ref from i))))
                        (when (eq? name 'heart-rate)
                          (do ([i 0 (fx+ i 1)]) ((fx= i n))
                            (when (fl= (flvector-ref to i) 0.0) (flvector-set! to i missing))))
                        (cons name to)))
                 names)])
      (keep-positions! in n)
      (let ([time (cdr (assq 'time in))]
            [out (map (lambda (name) (cons name (make-flvector n missing))) names)])
        (let ([out-time (cdr (assq 'time out))])
          (let loop ([i 0] [m 0])
            (if (fx< i n)
                (let ([t (flvector-ref time i)])
                  (cond
                    [(or (not (known? t)) (and (fx> m 0) (fl< t (flvector-ref out-time (fx- m 1)))))
                     (loop (fx+ i 1) m)]
                    [else
                     (let ([at (if (and (fx> m 0) (fl= t (flvector-ref out-time (fx- m 1)))) (fx- m 1) m)])
                       (for-each
                         (lambda (from to)
                           (let ([v (flvector-ref (cdr from) i)])
                             (when (known? v) (flvector-set! (cdr to) at v))))
                         in out)
                       (loop (fx+ i 1) (if (fx= at m) (fx+ m 1) m)))]))
                (map (lambda (p) (cons (car p) (first-of (cdr p) m))) out)))))))

  (define (first-of v n)
    (let ([out (make-flvector n)])
      (do ([i 0 (fx+ i 1)]) ((fx= i n) out)
        (flvector-set! out i (flvector-ref v i)))))

  (define (keep-positions! in n)
    (let ([latitude (assq 'latitude in)] [longitude (assq 'longitude in)])
      (if (and latitude longitude)
          (let ([lat (cdr latitude)] [lon (cdr longitude)])
            (do ([i 0 (fx+ i 1)]) ((fx= i n))
              (let ([a (flvector-ref lat i)] [o (flvector-ref lon i)])
                (unless (and (known? a) (known? o) (fl<= -90.0 a 90.0) (fl<= -180.0 o 180.0))
                  (flvector-set! lat i missing)
                  (flvector-set! lon i missing)))))
          (for-each
            (lambda (p) (when p (do ([i 0 (fx+ i 1)]) ((fx= i n)) (flvector-set! (cdr p) i missing))))
            (list latitude longitude)))))

  (define (ref series name i)
    (let ([p (assq name series)])
      (if p (flvector-ref (cdr p) i) missing)))

  (define (great-circle lat1 lon1 lat2 lon2)
    (let* ([radians (lambda (d) (fl/ (fl* d 3.141592653589793) 180.0))]
           [a (radians lat1)] [b (radians lat2)]
           [sa (flsin (fl/ (fl- b a) 2.0))] [so (flsin (fl/ (radians (fl- lon2 lon1)) 2.0))]
           [h (fl+ (fl* sa sa) (fl* (flcos a) (flcos b) so so))])
      (fl* 2.0 earth-radius (flasin (flmin 1.0 (flsqrt h))))))

  (define (median steps)
    (let* ([v (list->vector steps)] [n (vector-length v)])
      (vector-sort! fl< v)
      (if (fxodd? n)
          (vector-ref v (fxquotient n 2))
          (fl/ (fl+ (vector-ref v (fx- (fxquotient n 2) 1)) (vector-ref v (fxquotient n 2))) 2.0))))

  (define (ground series i j)
    (let ([d1 (ref series 'distance i)] [d2 (ref series 'distance j)])
      (cond
        [(and (known? d1) (known? d2)) (fl- d2 d1)]
        [else
         (let ([a1 (ref series 'latitude i)] [a2 (ref series 'latitude j)])
           (and (known? a1) (known? a2)
                (great-circle a1 (ref series 'longitude i) a2 (ref series 'longitude j))))])))

  ;; Where the file says when its timer stopped, a long gap it covered at a
  ;; moving speed was recorded time.
  (define (stretches series n timed?)
    (let* ([time (cond [(assq 'time series) => cdr] [else (make-flvector 0)])]
           [step (lambda (i) (fl- (flvector-ref time (fx+ i 1)) (flvector-ref time i)))]
           [limit (if (fx< n 2)
                      longest-pause
                      (flmax longest-pause
                             (fl* 3.0 (median (map step (iota (fx- n 1)))))))]
           [of (make-fxvector n 0)])
      (do ([i 1 (fx+ i 1)]) ((fx>= i n) of)
        (let* ([a (fx- i 1)] [d (step a)]
               [before (ref series 'stretch a)] [after (ref series 'stretch i)]
               [new? (or (and (known? before) (known? after) (not (fl= before after)))
                         (and (fl> d limit)
                              (let ([covered (ground series a i)])
                                (or (not covered)
                                    (fl< (fl/ covered d) moving-speed)
                                    (and (not timed?) (fl> d (flmax longest-gap limit)))))))])
          (fxvector-set! of i (if new? (fx+ (fxvector-ref of a) 1) (fxvector-ref of a)))))))

  (define (stretch-ranges of n)
    (let loop ([i 1] [from 0] [out '()])
      (cond
        [(fx= n 0) '()]
        [(fx= i n) (reverse (cons (cons from n) out))]
        [(fx= (fxvector-ref of i) (fxvector-ref of from)) (loop (fx+ i 1) from out)]
        [else (loop (fx+ i 1) i (cons (cons from i) out))])))

  (define (some-known? v)
    (let loop ([i 0])
      (and (fx< i (flvector-length v))
           (or (known? (flvector-ref v i)) (loop (fx+ i 1))))))

  (define (mean-of v from to)
    (do ([i from (fx+ i 1)] [sum 0.0 (fl+ sum (flvector-ref v i))])
      ((fx> i to) (fl/ sum (fixnum->flonum (fx+ (fx- to from) 1))))))

  (define (flhypot x y) (flsqrt (fl+ (fl* x x) (fl* y y))))

  ;; The mean of V over the samples within SPAN seconds either side of each
  ;; sample; times never go back.
  (define (windowed-means time v span)
    (let* ([m (flvector-length v)] [out (make-flvector m)] [sums (make-flvector (fx+ m 1) 0.0)])
      (do ([k 0 (fx+ k 1)]) ((fx= k m))
        (flvector-set! sums (fx+ k 1) (fl+ (flvector-ref sums k) (flvector-ref v k))))
      (let loop ([j 0] [lo 0] [hi 0])
        (if (fx< j m)
            (let* ([t (flvector-ref time j)]
                   [lo (let next ([lo lo]) (if (fl< (flvector-ref time lo) (fl- t span)) (next (fx+ lo 1)) lo))]
                   [hi (let next ([hi hi]) (if (and (fx< (fx+ hi 1) m) (fl<= (flvector-ref time (fx+ hi 1)) (fl+ t span))) (next (fx+ hi 1)) hi))])
              (flvector-set! out j (fl/ (fl- (flvector-ref sums (fx+ hi 1)) (flvector-ref sums lo))
                                        (fixnum->flonum (fx+ (fx- hi lo) 1))))
              (loop (fx+ j 1) lo hi))
            out))))

  (define (median-distance x y from to cx cy)
    (median (map (lambda (i) (let ([k (fx+ from i)]) (flhypot (fl- (flvector-ref x k) cx) (fl- (flvector-ref y k) cy))))
              (iota (fx+ (fx- to from) 1)))))

  ;; Noise makes a receiver that stands still wander, kilometres in ten
  ;; minutes of steps. It stands still where its mean position of half a
  ;; minute stays near one place longer than walking out of there would take;
  ;; the samples either side that are near it too join them.
  (define (still-spans time x y)
    (let* ([m (flvector-length x)]
           [sx (windowed-means time x still-window)]
           [sy (windowed-means time y still-window)]
           [long (fl/ still-radius moving-speed)])
      (define (core from to out)
        (if (and (fx>= (fx- to from) 2) (fl> (fl- (flvector-ref time to) (flvector-ref time from)) long))
            (cons (cons from to) out)
            out))
      (let loop ([k 1] [anchor 0] [cores '()])
        (cond
          [(fx>= k m) (widened x y (reverse (core anchor (fx- m 1) cores)))]
          [(fl> (flhypot (fl- (flvector-ref sx k) (flvector-ref sx anchor))
                         (fl- (flvector-ref sy k) (flvector-ref sy anchor)))
                still-radius)
           (loop (fx+ k 1) k (core anchor (fx- k 1) cores))]
          [else (loop (fx+ k 1) anchor cores)]))))

  (define (widened x y cores)
    (let ([m (flvector-length x)])
      (let loop ([cores cores] [free 0] [out '()])
        (if (null? cores)
            (reverse out)
            (let* ([from (fxmax free (car (car cores)))] [to (cdr (car cores))])
              (if (fx< (fx- to from) 2)
                  (loop (cdr cores) free out)
                  (let* ([cx (mean-of x from to)] [cy (mean-of y from to)]
                         [radius (flmax still-radius (fl* 3.0 (median-distance x y from to cx cy)))]
                         [near? (lambda (k) (fl<= (flhypot (fl- (flvector-ref x k) cx) (fl- (flvector-ref y k) cy)) radius))]
                         [from (let back ([k from]) (if (and (fx> k free) (near? (fx- k 1))) (back (fx- k 1)) k))]
                         [to (let on ([k to]) (if (and (fx< (fx+ k 1) m) (near? (fx+ k 1))) (on (fx+ k 1)) k))])
                    (loop (cdr cores) (fx+ to 1) (cons (vector from to cx cy) out)))))))))

  ;; The distance at each known position of one stretch, from TOTAL. Where the
  ;; receiver stands still only the way to that place and on from it counts.
  (define (distances-along! out time lat lon known total)
    (let* ([m (vector-length known)]
           [at (lambda (k) (vector-ref known k))]
           [t (make-flvector m)] [x (make-flvector m)] [y (make-flvector m)])
      (let* ([lat0 (flvector-ref lat (at 0))] [lon0 (flvector-ref lon (at 0))]
             [metres (fl/ (fl* earth-radius 3.141592653589793) 180.0)]
             [across (fl* metres (flcos (fl/ (fl* lat0 3.141592653589793) 180.0)))])
        (do ([k 0 (fx+ k 1)]) ((fx= k m))
          (let ([east (fl- (flvector-ref lon (at k)) lon0)])
            (flvector-set! t k (flvector-ref time (at k)))
            (flvector-set! x k (fl* across (cond [(fl> east 180.0) (fl- east 360.0)] [(fl< east -180.0) (fl+ east 360.0)] [else east])))
            (flvector-set! y k (fl* metres (fl- (flvector-ref lat (at k)) lat0))))))
      (let loop ([k 0] [spans (still-spans t x y)] [total total])
        (define (step)
          (if (fx= k 0)
              0.0
              (great-circle (flvector-ref lat (at (fx- k 1))) (flvector-ref lon (at (fx- k 1)))
                            (flvector-ref lat (at k)) (flvector-ref lon (at k)))))
        (cond
          [(fx= k m) total]
          [(and (pair? spans) (fx= k (vector-ref (car spans) 0)))
           (let* ([span (car spans)] [to (vector-ref span 1)] [cx (vector-ref span 2)] [cy (vector-ref span 3)]
                  [reached (fl+ total (step))]
                  [there (fl+ reached (flhypot (fl- (flvector-ref x k) cx) (fl- (flvector-ref y k) cy)))]
                  [on (fl+ there (flhypot (fl- (flvector-ref x to) cx) (fl- (flvector-ref y to) cy)))])
             (flvector-set! out (at k) reached)
             (do ([i (fx+ k 1) (fx+ i 1)]) ((fx= i to)) (flvector-set! out (at i) there))
             (flvector-set! out (at to) on)
             (loop (fx+ to 1) (cdr spans) on))]
          [else
           (let ([total (fl+ total (step))])
             (flvector-set! out (at k) total)
             (loop (fx+ k 1) spans total))]))))

  (define (computed-distance series time ranges n)
    (let ([out (make-flvector n missing)] [lat (assq 'latitude series)] [lon (assq 'longitude series)])
      (and lat (some-known? (cdr lat))
           (begin
             (fold-left
               (lambda (total range)
                 (let ([known (indices-known (cdr lat) range)])
                   (if (fx= (vector-length known) 0)
                       total
                       (distances-along! out time (cdr lat) (cdr lon) known total))))
               0.0 ranges)
             out))))

  (define (indices-known v range)
    (let loop ([i (fx- (cdr range) 1)] [out '()])
      (if (fx< i (car range))
          (list->vector out)
          (loop (fx- i 1) (if (known? (flvector-ref v i)) (cons i out) out)))))

  (define (computed-speed time distance ranges n)
    (let ([out (make-flvector n missing)])
      (for-each
        (lambda (range)
          (let* ([known (indices-known distance range)]
                 [m (vector-length known)]
                 [at (lambda (k) (flvector-ref time (vector-ref known k)))])
            (let loop ([j 0] [lo 0] [hi 0])
              (when (fx< j m)
                (let* ([t (at j)]
                       [lo (let next ([lo lo]) (if (fl< (at lo) (fl- t window)) (next (fx+ lo 1)) lo))]
                       [hi (let next ([hi hi]) (if (and (fx< (fx+ hi 1) m) (fl<= (at (fx+ hi 1)) (fl+ t window))) (next (fx+ hi 1)) hi))]
                       [first (fxmin lo (fxmax 0 (fx- j 1)))]
                       [last (fxmax hi (fxmin (fx- m 1) (fx+ j 1)))])
                  (when (fx> last first)
                    (flvector-set! out (vector-ref known j)
                      (fl/ (flmax 0.0 (fl- (flvector-ref distance (vector-ref known last))
                                           (flvector-ref distance (vector-ref known first))))
                           (fl- (at last) (at first)))))
                  (loop (fx+ j 1) lo hi))))))
        ranges)
      out))

  (define (moving-intervals time distance ranges)
    (apply append
      (map
        (lambda (range)
          (let* ([from (flvector-ref time (car range))]
                 [to (flvector-ref time (fx- (cdr range) 1))]
                 [known (if distance (indices-known distance range) '#())]
                 [m (vector-length known)]
                 [at (lambda (k) (flvector-ref time (vector-ref known k)))])
            (if (fx= m 0)
                (list (cons from to))
                (let loop ([i 0] [lo 0] [hi 0] [out (list (cons from (at 0)) (cons (at (fx- m 1)) to))])
                  (if (fx= i (fx- m 1))
                      out
                      (let* ([a (at i)] [b (at (fx+ i 1))]
                             [lo (let next ([lo lo]) (if (fl< (at lo) (fl- a window)) (next (fx+ lo 1)) lo))]
                             [hi (let next ([hi (fxmax hi (fx+ i 1))])
                                   (if (and (fx< (fx+ hi 1) m) (fl<= (at (fx+ hi 1)) (fl+ b window))) (next (fx+ hi 1)) hi))]
                             [gained (fl- (flvector-ref distance (vector-ref known hi))
                                          (flvector-ref distance (vector-ref known lo)))])
                        (loop (fx+ i 1) lo hi
                          (if (fl>= (fl/ gained (fl- (at hi) (at lo))) moving-speed)
                              (cons (cons a b) out)
                              out))))))))
        ranges)))

  (define (covered intervals from to)
    (fold-left
      (lambda (total interval)
        (fl+ total (flmax 0.0 (fl- (flmin to (cdr interval)) (flmax from (car interval))))))
      0.0 intervals))

  (define (weights time ranges n)
    (let ([out (make-flvector n 0.0)])
      (for-each
        (lambda (range)
          (do ([i (fx+ (car range) 1) (fx+ i 1)]) ((fx>= i (cdr range)))
            (let ([half (fl/ (fl- (flvector-ref time i) (flvector-ref time (fx- i 1))) 2.0)])
              (flvector-set! out i (fl+ (flvector-ref out i) half))
              (flvector-set! out (fx- i 1) (fl+ (flvector-ref out (fx- i 1)) half)))))
        ranges)
      out))

  ;; The spread of the noise in altitude from one sample to the next, from
  ;; the median of its second differences, which a steady slope leaves 0.
  (define (altitude-noise altitude ranges)
    (let ([differences
           (fold-left
             (lambda (out range)
               (let* ([known (indices-known altitude range)]
                      [at (lambda (k) (flvector-ref altitude (vector-ref known k)))])
                 (do ([k 1 (fx+ k 1)]
                      [out out (cons (flabs (fl+ (at (fx- k 1)) (fl* -2.0 (at k)) (at (fx+ k 1)))) out)])
                   ((fx>= k (fx- (vector-length known) 1)) out))))
             '() ranges)])
      ;; The median of a normal spread's absolute values is 0.6745 of it, and
      ;; a second difference of noise spreads by the root of 6.
      (if (null? differences) 0.0 (fl/ (median differences) (fl* 0.6745 (flsqrt 6.0))))))

  ;; Noisy altitude is averaged longer, and climbs by more than what is left of
  ;; its noise, or flat ground would climb hundreds of metres. Returns the
  ;; seconds either side to average over and the least change that counts.
  (define (smoothing time altitude ranges n)
    (let ([noise (altitude-noise altitude ranges)])
      (if (fl<= noise quiet-noise)
          (cons window climb-step)
          (let* ([span (flmin most-window (fl* window (flexpt (fl/ noise quiet-noise) 2.0)))]
                 [apart (flmax 1.0 (median (map (lambda (i) (fl- (flvector-ref time (fx+ i 1)) (flvector-ref time i))) (iota (fx- n 1)))))]
                 [averaged (fl+ 1.0 (fl/ (fl* 2.0 span) apart))])
            (cons span (flmax climb-step (fl* 5.0 (fl/ noise (flsqrt averaged)))))))))

  (define (smoothed time altitude ranges n span)
    (let ([out (make-flvector n missing)])
      (for-each
        (lambda (range)
          (let* ([known (indices-known altitude range)]
                 [m (vector-length known)]
                 [at (lambda (k) (flvector-ref time (vector-ref known k)))])
            (let loop ([j 0] [lo 0] [hi 0])
              (when (fx< j m)
                (let* ([t (at j)]
                       [lo (let next ([lo lo]) (if (fl< (at lo) (fl- t span)) (next (fx+ lo 1)) lo))]
                       [hi (let next ([hi hi]) (if (and (fx< (fx+ hi 1) m) (fl<= (at (fx+ hi 1)) (fl+ t span))) (next (fx+ hi 1)) hi))])
                  (let sum ([k lo] [total 0.0])
                    (if (fx<= k hi)
                        (sum (fx+ k 1) (fl+ total (flvector-ref altitude (vector-ref known k))))
                        (flvector-set! out (vector-ref known j) (fl/ total (fixnum->flonum (fx+ (fx- hi lo) 1))))))
                  (loop (fx+ j 1) lo hi))))))
        ranges)
      out))

  (define (known-between v from to)
    (let loop ([i (fx- to 1)] [out '()])
      (if (fx< i from)
          out
          (let ([x (flvector-ref v i)])
            (loop (fx- i 1) (if (known? x) (cons x out) out))))))

  (define (climbed heights step)
    (if (null? heights)
        (values #f #f)
        (let loop ([rest (cdr heights)] [reference (car heights)] [up 0.0] [down 0.0])
          (if (null? rest)
              (values up down)
              (let ([v (car rest)])
                (cond
                  [(fl>= v (fl+ reference step)) (loop (cdr rest) v (fl+ up (fl- v reference)) down)]
                  [(fl<= v (fl- reference step)) (loop (cdr rest) v up (fl+ down (fl- reference v)))]
                  [else (loop (cdr rest) reference up down)]))))))

  (define (mean v weight from to counts?)
    (let loop ([i from] [sum 0.0] [total 0.0] [plain 0.0] [n 0])
      (if (fx< i to)
          (let ([x (flvector-ref v i)] [w (flvector-ref weight i)])
            (if (and (known? x) (counts? x))
                (loop (fx+ i 1) (fl+ sum (fl* w x)) (fl+ total w) (fl+ plain x) (fx+ n 1))
                (loop (fx+ i 1) sum total plain n)))
          (cond
            [(fx= n 0) #f]
            [(fl> total 0.0) (fl/ sum total)]
            [else (fl/ plain (fixnum->flonum n))]))))

  ;; The fourth power makes hard minutes count for more, as they do for a
  ;; rider: the mean of the last half minute at each sample, to the fourth,
  ;; averaged, and its fourth root. It needs power about each second.
  (define (weighted-power series time weight ranges n)
    (let* ([power (cond [(assq 'power series) => cdr] [else #f])]
           [known (if power (length (known-between power 0 n)) 0)])
      (and (fx> n 1)
           (>= known (* 4/5 n))
           (fl<= (median (map (lambda (i) (fl- (flvector-ref time (fx+ i 1)) (flvector-ref time i))) (iota (fx- n 1)))) 2.0)
           (let ([rolled (make-flvector n missing)])
             (for-each
               (lambda (range)
                 (let loop ([i (car range)] [from (car range)] [sum 0.0] [count 0])
                   (when (fx< i (cdr range))
                     (let ([p (flvector-ref power i)] [t (flvector-ref time i)])
                       (let-values ([(sum count) (if (known? p) (values (fl+ sum p) (fx+ count 1)) (values sum count))])
                         (let drop ([from from] [sum sum] [count count])
                           (if (fl<= (flvector-ref time from) (fl- t power-window))
                               (let ([old (flvector-ref power from)])
                                 (if (known? old)
                                     (drop (fx+ from 1) (fl- sum old) (fx- count 1))
                                     (drop (fx+ from 1) sum count)))
                               (begin
                                 (when (fx> count 0) (flvector-set! rolled i (flexpt (flmax 0.0 (fl/ sum (fixnum->flonum count))) 4.0)))
                                 (loop (fx+ i 1) from sum count)))))))))
               ranges)
             (let ([m (mean rolled weight 0 n (lambda (x) #t))]) (and m (flexpt m 0.25)))))))

  (define (given-figures figures)
    (filter values
      (map (lambda (p)
             (let ([name (car p)] [v (value (cdr p))])
               (and (known? v)
                    (or (memq name '(climb descent)) (not (fl= v 0.0)))
                    (cons name v))))
        figures)))

  (define (with figures name v)
    (if v
        (cons (cons name v) (remp (lambda (p) (eq? (car p) name)) figures))
        figures))

  (define (from-samples series weight heights step from to)
    (let* ([heights (known-between heights from to)]
           [average (lambda (name counts?)
                      (cond [(assq name series) => (lambda (p) (mean (cdr p) weight from to counts?))] [else #f]))]
           [positive (lambda (x) (fl> x 0.0))])
      (let-values ([(up down) (climbed heights step)])
        (list (cons 'climb up)
              (cons 'descent down)
              (cons 'highest (and (pair? heights) (apply flmax heights)))
              (cons 'lowest (and (pair? heights) (apply flmin heights)))
              (cons 'average-heart-rate (average 'heart-rate positive))
              (cons 'average-cadence (average 'cadence positive))
              (cons 'average-power (average 'power (lambda (x) #t)))))))

  (define (add-computed given computed)
    (fold-left
      (lambda (figures c)
        (if (and (cdr c) (or (memq (car c) '(highest lowest)) (not (assq (car c) given))))
            (with figures (car c) (cdr c))
            figures))
      given computed))

  (define (get figures name) (cond [(assq name figures) => cdr] [else #f]))

  (define (speed-figures figures distance left-out moving)
    (if (and distance (fl> moving 0.0))
        (with figures 'average-speed (fl/ (flmax 0.0 (fl- distance left-out)) moving))
        figures))

  (define (read-distance time distance t n)
    (let loop ([i 0] [before #f])
      (cond
        [(fx= i n) (and before (flvector-ref distance before))]
        [(not (known? (flvector-ref distance i))) (loop (fx+ i 1) before)]
        [(fl< (flvector-ref time i) t) (loop (fx+ i 1) i)]
        [(not before) (flvector-ref distance i)]
        [(fl= (flvector-ref time i) t) (flvector-ref distance i)]
        [else
         (let ([t0 (flvector-ref time before)] [d0 (flvector-ref distance before)])
           (fl+ d0 (fl* (fl- (flvector-ref distance i) d0)
                        (fl/ (fl- t t0) (fl- (flvector-ref time i) t0)))))])))

  ;; The distance gained between stretches from FROM to TO. A file's own
  ;; distance counts it while the moving time does not, so a speed leaves it
  ;; out.
  (define (between-stretches time distance ranges from to n)
    (let loop ([ranges ranges] [total 0.0])
      (if (or (null? ranges) (null? (cdr ranges)))
          total
          (let ([lo (flmax from (flvector-ref time (fx- (cdr (car ranges)) 1)))]
                [hi (flmin to (flvector-ref time (car (cadr ranges))))])
            (loop (cdr ranges)
              (if (fl> hi lo)
                  (fl+ total (fl- (read-distance time distance hi n) (read-distance time distance lo n)))
                  total))))))

  (define (first-at time t n)
    (let loop ([i 0])
      (if (and (fx< i n) (fl< (flvector-ref time i) t)) (loop (fx+ i 1)) i)))

  (define (derive r position)
    (check-recording r)
    (let* ([sport (field r 'sport #f)]
           [series (field r 'series '())]
           [cleaned (if (null? series) '() (clean series))]
           [n (if (null? cleaned) 0 (flvector-length (cdr (assq 'time cleaned))))]
           [cleaned (if (fx= n 0) '() cleaned)]
           [time (if (fx= n 0) (make-flvector 0) (cdr (assq 'time cleaned)))]
           [of (stretches cleaned n (field r 'timed #f))]
           [ranges (stretch-ranges of n)]
           [distance (cond
                       [(assq 'distance cleaned) => (lambda (p) (if (some-known? (cdr p)) (cdr p) (computed-distance cleaned time ranges n)))]
                       [else (and (fx> n 0) (computed-distance cleaned time ranges n))])]
           [speed (cond
                    [distance (computed-speed time distance ranges n)]
                    [(assq 'speed cleaned) => cdr]
                    [else #f])]
           [weight (weights time ranges n)]
           [altitude (cond [(assq 'altitude cleaned) => cdr] [else (make-flvector n missing)])]
           [smooth (if (fx< n 2) (cons window climb-step) (smoothing time altitude ranges n))]
           [heights (smoothed time altitude ranges n (car smooth))]
           [intervals (moving-intervals time distance ranges)]
           [given (given-figures (field r 'figures '()))]
           [span (and (fx> n 0) (fl- (flvector-ref time (fx- n 1)) (flvector-ref time 0)))]
           [elapsed (or (get given 'elapsed-time) span)]
           [whole-pool? (eq? sport 'pool-swimming)])
      (unless elapsed (wrong no-times))
      (let* ([timer (let ([t (or (get given 'timer-time)
                                 (and (fx> n 0)
                                      (fold-left (lambda (total range)
                                                   (fl+ total (fl- (flvector-ref time (fx- (cdr range) 1))
                                                                   (flvector-ref time (car range)))))
                                        0.0 ranges))
                                 elapsed)])
                      (flmin elapsed t))]
             [moving (if (and distance (not whole-pool?))
                         (flmin timer (fold-left (lambda (total i) (fl+ total (fl- (cdr i) (car i)))) 0.0 intervals))
                         timer)]
             [total-distance (or (get given 'distance)
                                 (and distance (apply flmax (known-between distance 0 n))))]
             [figures (add-computed given (from-samples cleaned weight heights (cdr smooth) 0 n))]
             [figures (with (with (with (with figures 'elapsed-time elapsed) 'timer-time timer) 'moving-time moving)
                        'distance total-distance)]
             [figures (speed-figures figures total-distance
                        (if distance (between-stretches time distance ranges -inf.0 +inf.0 n) 0.0)
                        moving)]
             [figures (with figures 'weighted-power (weighted-power cleaned time weight ranges n))]
             [end (flmax elapsed (if (fx> n 0) (flvector-ref time (fx- n 1)) 0.0))]
             [laps (let loop ([laps (field r 'laps '())] [out '()])
                     (if (null? laps)
                         (reverse out)
                         (let* ([lap (car laps)]
                                [given (given-figures (remp (lambda (p) (eq? (car p) 'start)) lap))]
                                [from (inexact (cdr (assq 'start lap)))]
                                [next (and (pair? (cdr laps)) (inexact (cdr (assq 'start (cadr laps)))))]
                                ;; Apple's watch leaves a pause out of a
                                ;; lap's elapsed time, and the next lap says
                                ;; where it ended.
                                [to (cond
                                      [(get given 'elapsed-time) => (lambda (e) (flmax (fl+ from e) (or next from)))]
                                      [else (or next end)])]
                                [elapsed (let ([e (get given 'elapsed-time)]) (if (and e (fl= to (fl+ from e))) e (flmax 0.0 (fl- to from))))]
                                [timer (flmin elapsed
                                         (or (get given 'timer-time)
                                             (if (fx> n 0)
                                                 (covered (map (lambda (range)
                                                                 (cons (flvector-ref time (car range))
                                                                       (flvector-ref time (fx- (cdr range) 1))))
                                                            ranges)
                                                          from to)
                                                 elapsed)))]
                                [moving (if (and distance (not whole-pool?))
                                            (flmin timer (covered intervals from to))
                                            timer)]
                                [lap-distance (or (get given 'distance)
                                                  (and distance
                                                       (fl- (read-distance time distance to n) (read-distance time distance from n))))]
                                [figures (add-computed given (from-samples cleaned weight heights (cdr smooth) (first-at time from n) (first-at time to n)))]
                                [figures (with (with (with (with figures 'elapsed-time elapsed) 'timer-time timer) 'moving-time moving)
                                           'distance lap-distance)]
                                [figures (speed-figures figures lap-distance
                                           (if distance (between-stretches time distance ranges from to n) 0.0)
                                           moving)])
                           (loop (cdr laps) (cons (cons (cons 'start from) figures) out)))))]
             [out (and (fx> n 0)
                       (let* ([replaced (lambda (series name v) (if v (with series name v) series))]
                              [series (replaced cleaned 'distance distance)]
                              [series (replaced series 'speed speed)]
                              [series (with series 'stretch
                                        (let ([v (make-flvector n)])
                                          (do ([i 0 (fx+ i 1)]) ((fx= i n) v)
                                            (flvector-set! v i (fixnum->flonum (fxvector-ref of i))))))])
                         (filter (lambda (p) (some-known? (cdr p))) series)))])
        (make-derived (field r 'place position) sport (field r 'start #f) (field r 'zone #f) (field r 'name #f)
          (field r 'device #f) figures laps (or out '())))))

  ;; Finite numbers as large as a flonum holds make infinities and NaNs of
  ;; the sums, and times no date or 64-bit column holds.
  (define (check-range d)
    (let ([start (inexact (derived-start d))]
          [elapsed (cdr (assq 'elapsed-time (derived-figures d)))])
      (unless (and (fl<= (flabs start) farthest)
                   (fl<= (flabs (fl+ start elapsed)) farthest)
                   (for-all (lambda (figures) (for-all (lambda (p) (flfinite? (cdr p))) figures))
                     (cons (derived-figures d) (derived-laps d))))
        (wrong "a value out of range"))))

  (define (derive-recordings recordings)
    (unless (list? recordings) (wrong "a value of the wrong type" 'recordings recordings))
    (when (null? recordings) (wrong "holds no activity"))
    (let loop ([rest recordings] [position 1] [places '()] [out '()])
      (if (null? rest)
          (reverse out)
          (let ([d (derive (car rest) position)])
            (check-range d)
            (when (memv (derived-place d) places) (wrong "two recordings of one place" (derived-place d)))
            (loop (cdr rest) (fx+ position 1) (cons (derived-place d) places) (cons d out)))))))
