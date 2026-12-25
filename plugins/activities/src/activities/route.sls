(library (activities route)
  (export route-path route-width route-height)
  (import (chezscheme))

  ;; In tenths of the units the drawing is laid out in, so that whole
  ;; numbers draw it.
  (define route-width 360)
  (define route-height 220)

  (define margin 15.0)
  (define most-points 1500)
  (define fewest-points 20)
  ;; In degrees of latitude: some 45 m, under which a drift of the
  ;; device's position would be drawn as a route.
  (define least-span 0.0004)
  (define tolerance 3.5)

  (define (known? x) (not (flnan? x)))

  (define (places latitude longitude)
    (let loop ([i (fx- (flvector-length latitude) 1)] [out '()] [n 0])
      (cond
        [(fx< i 0) (values (list->vector out) n)]
        [(and (known? (flvector-ref latitude i)) (known? (flvector-ref longitude i))) (loop (fx- i 1) (cons i out) (fx+ n 1))]
        [else (loop (fx- i 1) out n)])))

  (define (extent v)
    (let loop ([i 1] [low (flvector-ref v 0)] [high (flvector-ref v 0)])
      (if (fx= i (flvector-length v))
          (values low high)
          (loop (fx+ i 1) (flmin low (flvector-ref v i)) (flmax high (flvector-ref v i))))))

  (define (tabulate n f)
    (let ([v (make-flvector n)])
      (do ([i 0 (fx+ i 1)]) ((fx= i n) v) (flvector-set! v i (f i)))))

  ;; The points a line needs to stay within the tolerance of all of them,
  ;; by Douglas and Peucker's rule.
  (define (kept xs ys)
    (let* ([n (flvector-length xs)] [keep (make-vector n #f)])
      (vector-set! keep 0 #t)
      (vector-set! keep (fx- n 1) #t)
      (let split ([from 0] [to (fx- n 1)])
        (when (fx> (fx- to from) 1)
          (let* ([x (flvector-ref xs from)] [y (flvector-ref ys from)]
                 [dx (fl- (flvector-ref xs to) x)] [dy (fl- (flvector-ref ys to) y)]
                 [long (flsqrt (fl+ (fl* dx dx) (fl* dy dy)))])
            (let loop ([i (fx+ from 1)] [farthest 0.0] [at #f])
              (if (fx< i to)
                  (let* ([px (fl- (flvector-ref xs i) x)] [py (fl- (flvector-ref ys i) y)]
                         [away (if (fl> long 0.0)
                                   (fl/ (flabs (fl- (fl* dx py) (fl* px dy))) long)
                                   (flsqrt (fl+ (fl* px px) (fl* py py))))])
                    (if (fl> away farthest) (loop (fx+ i 1) away i) (loop (fx+ i 1) farthest at)))
                  (when (and at (fl> farthest tolerance))
                    (vector-set! keep at #t)
                    (split from at)
                    (split at to)))))))
      keep))

  (define (whole x) (flonum->fixnum (flround x)))

  (define (path xs ys)
    (let ([keep (kept xs ys)])
      (let-values ([(p text) (open-string-output-port)])
        (let loop ([i 1] [x (whole (flvector-ref xs 0))] [y (whole (flvector-ref ys 0))])
          (when (fx= i 1) (fprintf p "M~a ~al" x y))
          (when (fx< i (flvector-length xs))
            (if (vector-ref keep i)
                (let ([nx (whole (flvector-ref xs i))] [ny (whole (flvector-ref ys i))])
                  (fprintf p "~a ~a " (fx- nx x) (fx- ny y))
                  (loop (fx+ i 1) nx ny))
                (loop (fx+ i 1) x y))))
        (text))))

  (define (route-path latitude longitude)
    (let-values ([(at n) (places latitude longitude)])
      (and (fx>= n fewest-points)
           (let* ([step (fxmax 1 (fxquotient n most-points))] [m (fx+ 1 (fxquotient (fx- n 1) step))]
                  [index (lambda (i) (vector-ref at (fx* i step)))]
                  [shrink (flcos (fl/ (fl* (flvector-ref latitude (vector-ref at 0)) 3.141592653589793) 180.0))]
                  [xs (tabulate m (lambda (i) (fl* shrink (flvector-ref longitude (index i)))))]
                  [ys (tabulate m (lambda (i) (fl- (flvector-ref latitude (index i)))))])
             (let-values ([(west east) (extent xs)] [(north south) (extent ys)])
               (let ([wide (fl- east west)] [high (fl- south north)]
                     [room-wide (fl- (fixnum->flonum route-width) (fl* 2.0 margin))]
                     [room-high (fl- (fixnum->flonum route-height) (fl* 2.0 margin))])
                 (and (fl>= (flmax wide high) least-span)
                      (let* ([scale (flmin (fl/ room-wide (flmax wide 1e-9)) (fl/ room-high (flmax high 1e-9)))]
                             [left (fl/ (fl- (fixnum->flonum route-width) (fl* scale wide)) 2.0)]
                             [top (fl/ (fl- (fixnum->flonum route-height) (fl* scale high)) 2.0)]
                             [placed (lambda (v low from) (tabulate m (lambda (i) (fl+ from (fl* scale (fl- (flvector-ref v i) low))))))])
                        (path (placed xs west left) (placed ys north top)))))))))))
