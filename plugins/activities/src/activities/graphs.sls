(library (activities graphs)
  (export vector-of thin smoothed thinned-count thinned-time thinned-distance thinned-latitude thinned-longitude thinned-stretch thinned-values
          known? known-values mean largest quantile value-range
          distance-at time-at pauses pause-start pause-end pause-distance lost-spans)
  (import (chezscheme))

  (define missing +nan.0)
  (define (known? x) (not (flnan? x)))

  (define (vector-of f samples)
    (let* ([n (flvector-length samples)] [out (make-vector n)])
      (do ([i 0 (fx+ i 1)]) ((fx= i n) out) (vector-set! out i (f (flvector-ref samples i))))))

  ;; What a page is given of the samples: no more than it can show. A mean
  ;; of times or positions may be where nothing was recorded, so those are
  ;; the middle sample's of each group.
  (define-record-type thinned
    (sealed #t)
    (fields count time distance latitude longitude stretch values))

  (define (column series name) (cond [(assq name series) => cdr] [else #f]))

  ;; A distance grows, so where it is missing the last one known holds.
  (define (filled distance)
    (let* ([n (flvector-length distance)] [out (make-flvector n)])
      (let loop ([i 0] [last 0.0])
        (if (fx= i n)
            out
            (let* ([v (flvector-ref distance i)] [v (if (known? v) (flmax last v) last)])
              (flvector-set! out i v)
              (loop (fx+ i 1) v))))))

  (define (groups stretch n size)
    (let loop ([i 0] [out '()])
      (if (fx>= i n)
          (reverse out)
          (let ([end (let to ([j (fx+ i 1)])
                       (if (and (fx< j n) (fx< j (fx+ i size))
                                (or (not stretch) (fl= (flvector-ref stretch j) (flvector-ref stretch i))))
                           (to (fx+ j 1))
                           j))])
            (loop end (cons (cons i end) out))))))

  (define (group-mean v from to)
    (let loop ([i from] [sum 0.0] [n 0])
      (cond
        [(fx< i to) (let ([x (flvector-ref v i)]) (if (known? x) (loop (fx+ i 1) (fl+ sum x) (fx+ n 1)) (loop (fx+ i 1) sum n)))]
        [(fx= n 0) missing]
        [else (fl/ sum (fixnum->flonum n))])))

  (define (thin series most)
    (let* ([time (column series 'time)] [n (flvector-length time)] [stretch (column series 'stretch)]
           [groups (list->vector (groups stretch n (fxmax 1 (fxquotient (fx+ n most -1) most))))] [m (vector-length groups)]
           [each (lambda (value-of)
                   (let ([out (make-flvector m)])
                     (do ([i 0 (fx+ i 1)]) ((fx= i m) out)
                       (let ([g (vector-ref groups i)]) (flvector-set! out i (value-of (car g) (cdr g)))))))]
           [middle (lambda (v) (and v (each (lambda (from to) (flvector-ref v (fxquotient (fx+ from to -1) 2))))))]
           [distance (column series 'distance)] [distance (and distance (middle (filled distance)))])
      ;; Standing still all the time, an activity has no way to draw along.
      (make-thinned m (middle time) (and distance (fl> (flvector-ref distance (fx- m 1)) 0.0) distance)
        (middle (column series 'latitude)) (middle (column series 'longitude))
        (or (middle stretch) (make-flvector m 0.0))
        (map (lambda (s) (cons (car s) (each (lambda (from to) (group-mean (cdr s) from to)))))
          (remp (lambda (s) (memq (car s) '(time distance latitude longitude stretch))) series)))))

  (define (smoothed values samples seconds)
    (let* ([time (thinned-time samples)] [stretch (thinned-stretch samples)] [n (thinned-count samples)] [out (make-flvector n missing)]
           [near? (lambda (i j) (and (fl= (flvector-ref stretch i) (flvector-ref stretch j))
                                     (fl<= (flabs (fl- (flvector-ref time i) (flvector-ref time j))) seconds)))])
      (let loop ([i 0] [from 0] [to 0])
        (if (fx= i n)
            out
            (let* ([from (let next ([from from]) (if (near? i from) from (next (fx+ from 1))))]
                   [to (let next ([to (fxmax to i)]) (if (and (fx< (fx+ to 1) n) (near? i (fx+ to 1))) (next (fx+ to 1)) to))])
              (when (known? (flvector-ref values i)) (flvector-set! out i (group-mean values from (fx+ to 1))))
              (loop (fx+ i 1) from to))))))

  (define (known-values v)
    (let loop ([i (fx- (flvector-length v) 1)] [out '()])
      (if (fx< i 0) out (loop (fx- i 1) (let ([x (flvector-ref v i)]) (if (known? x) (cons x out) out))))))

  (define (mean numbers) (if (null? numbers) #f (/ (fold-left fl+ 0.0 numbers) (length numbers))))

  (define (largest numbers) (if (null? numbers) #f (fold-left flmax (car numbers) (cdr numbers))))

  (define (quantile sorted q)
    (let ([last (fx- (vector-length sorted) 1)])
      (vector-ref sorted (max 0 (min last (exact (round (* q last))))))))

  ;; The shares leave out stops and slips of a sensor, and LEAST keeps a
  ;; steady value from being drawn as a rough one.
  (define (value-range all low-share high-share least from-zero?)
    (let* ([sorted (vector-sort fl< (list->vector all))]
           [low (if from-zero? 0.0 (quantile sorted low-share))] [high (quantile sorted high-share)]
           [short (fl- least (fl- high low))]
           [low (if (fl> short 0.0) (fl- low (fl/ short 2.0)) low)] [high (if (fl> short 0.0) (fl+ high (fl/ short 2.0)) high)]
           [room (fl* 0.08 (fl- high low))])
      (values (if from-zero? 0.0 (fl- low room)) (fl+ high room))))

  (define (interpolated xs ys x)
    (let ([last (fx- (flvector-length xs) 1)])
      (cond
        [(<= x (flvector-ref xs 0)) (flvector-ref ys 0)]
        [(>= x (flvector-ref xs last)) (flvector-ref ys last)]
        [else
         (let loop ([from 0] [to last])
           (if (fx> (fx- to from) 1)
               (let ([mid (fxquotient (fx+ from to) 2)]) (if (<= (flvector-ref xs mid) x) (loop mid to) (loop from mid)))
               (let ([a (flvector-ref xs from)] [b (flvector-ref xs to)] [c (flvector-ref ys from)] [d (flvector-ref ys to)])
                 (if (fl= a b) c (+ c (* (- d c) (/ (- x a) (- b a))))))))])))

  (define (distance-at samples t) (interpolated (thinned-time samples) (thinned-distance samples) t))
  (define (time-at samples d) (interpolated (thinned-distance samples) (thinned-time samples) d))

  (define-record-type pause
    (sealed #t)
    (fields start end distance))

  (define (pauses samples)
    (let ([time (thinned-time samples)] [stretch (thinned-stretch samples)] [distance (thinned-distance samples)])
      (let loop ([i 1] [out '()])
        (cond
          [(fx>= i (thinned-count samples)) (reverse out)]
          [(fl= (flvector-ref stretch i) (flvector-ref stretch (fx- i 1))) (loop (fx+ i 1) out)]
          [else
           (loop (fx+ i 1)
             (cons (make-pause (flvector-ref time (fx- i 1)) (flvector-ref time i) (and distance (flvector-ref distance i))) out))]))))

  (define (lost-spans samples least)
    (let ([latitude (thinned-latitude samples)] [time (thinned-time samples)] [n (thinned-count samples)])
      (let loop ([i 0] [out '()])
        (cond
          [(fx= i n) (reverse out)]
          [(known? (flvector-ref latitude i)) (loop (fx+ i 1) out)]
          [else
           (let ([end (let to ([j i]) (if (and (fx< (fx+ j 1) n) (not (known? (flvector-ref latitude (fx+ j 1))))) (to (fx+ j 1)) j))])
             (loop (fx+ end 1)
               (if (>= (fl- (flvector-ref time end) (flvector-ref time i)) least) (cons (cons i end) out) out)))])))))
