#!tuna
(import (tuna) (test) (activities figures))

(define (recording sport times . rest)
  `((sport . ,sport) (start . 0)
    (series (time . ,(list->vector times))
            ,@(map (lambda (s) (cons (car s) (list->vector (cadr s)))) rest))))

(define (run times . rest) (apply recording 'running times rest))

(define (derived r) (car (derive-recordings (list r))))

(define (figure d name) (cond [(assq name (derived-figures d)) => cdr] [else #f]))

(define (figures d . names) (map (lambda (name) (figure d name)) names))

(define (series d name) (cond [(assq name (derived-series d)) => (lambda (p) (flvector->list* (cdr p)))] [else #f]))

(define (flvector->list* v)
  (map (lambda (i) (let ([x (flvector-ref v i)]) (if (flnan? x) #f x))) (iota (flvector-length v))))

(define times '(0 10 20 30 40 100 110 120))
(define hearts '(100 100 100 100 100 160 160 160))

(test "a long step with nothing covered ends a stretch, so the pause counts in no time and no average"
  (let ([d (derived (run times `(distance (0 30 60 90 120 120 150 180)) `(heart-rate ,hearts)))])
    (check-equal? '(0. 0. 0. 0. 0. 1. 1. 1.) (series d 'stretch))
    (check-equal? '(120. 60. 60. 3. 120.)
      (figures d 'elapsed-time 'timer-time 'moving-time 'average-speed 'average-heart-rate))))

(test "a long step that covered ground is no pause"
  (let ([d (derived (run times `(distance (0 30 60 90 120 300 330 360)) `(heart-rate ,hearts)))])
    (check-equal? '(0. 0. 0. 0. 0. 0. 0. 0.) (series d 'stretch))
    (check-equal? '(120. 120. 125.) (figures d 'timer-time 'moving-time 'average-heart-rate))))

(test "time standing still counts to the timer and not as moving"
  (let ([d (derived (run '(0 10 20 30 40 50 60) `(distance (0 30 60 60 60 60 90))))])
    (check-equal? '(60. 30.) (figures d 'timer-time 'moving-time))))

(test "climb and descent count steps of a metre or more from the last counted height"
  (let ([d (derived (run '(0 10 20 30 40) '(altitude (10 10.9 12 11.5 10.9))))])
    (check-equal? 2.0 (figure d 'climb))
    (check (< (abs (- 1.1 (figure d 'descent))) 1e-9))
    (check-equal? '(12. 10.) (figures d 'highest 'lowest))))

(test "altitudes within 5 s either side are averaged"
  (let ([d (derived (run '(0 1 2 3 4 100 101 102 103 104)
                      '(altitude (0 4 0 4 0 100 104 100 104 100))))])
    (check-equal? '(101.6 1.6) (figures d 'highest 'lowest))))

(test "a change of the reader's stretch ends a stretch at any step"
  (check-equal? '(0. 0. 1. 1.)
    (series (derived (run '(0 1 2 3) '(distance (0 3 6 9)) '(stretch (0 0 1 1)))) 'stretch)))

(test "a step over the limit with no ground known ends a stretch"
  (check-equal? '(0. 0. 0. 1.)
    (series (derived (run '(0 1 2 30) '(heart-rate (90 90 90 90)))) 'stretch)))

(test "ground from positions keeps a long step that moved, and a standing one ends the stretch"
  (check-equal? '(0. 0. 0. 0.)
    (series (derived (run '(0 1 2 30) '(latitude (50 50.00001 50.00002 50.0003)) '(longitude (10 10 10 10)))) 'stretch))
  (check-equal? '(0. 0. 0. 1.)
    (series (derived (run '(0 1 2 30) '(latitude (50 50.00001 50.00002 50.00002)) '(longitude (10 10 10 10)))) 'stretch)))

(test "a step over a minute ends a stretch however far it went"
  (check-equal? '(0. 0. 0. 0. 1.)
    (series (derived (run '(0 1 2 3 70) '(distance (0 3 6 9 900)))) 'stretch)))

(test "a sparse file's limit is three times its median step"
  (check-equal? '(0. 0. 0. 0.)
    (series (derived (run '(0 30 60 140) '(heart-rate (90 90 90 90)))) 'stretch))
  (check-equal? '(0. 0. 0. 1.)
    (series (derived (run '(0 30 60 160) '(heart-rate (90 90 90 90)))) 'stretch)))

(test "a speed where steps are longer than the window is taken over the neighbours"
  (check-equal? '(3. 3. 3.) (series (derived (run '(0 14 28) '(distance (0 42 84)))) 'speed)))

(test "a sample that goes back is dropped, and one of the same time is merged, its known values winning"
  (let ([d (derived (run '(0 10 5 20 20 30) '(distance (0 30 99 60 #f 90)) '(heart-rate (90 91 92 93 94 95))))])
    (check-equal? '(0. 10. 20. 30.) (series d 'time))
    (check-equal? '(0. 30. 60. 90.) (series d 'distance))
    (check-equal? '(90. 91. 94. 95.) (series d 'heart-rate))))

(test "a sample with no time, a value that is no number and a position out of range are missing"
  (let ([d (derived (run `(0 #f ,+inf.0 10) `(heart-rate (90 91 92 ,+nan.0)) '(latitude (50 50 50 91)) '(longitude (10 10 10 10))))])
    (check-equal? '(0. 10.) (series d 'time))
    (check-equal? '(90. #f) (series d 'heart-rate))
    (check-equal? '(50. #f) (series d 'latitude))
    (check-equal? '(10. #f) (series d 'longitude))))

(test "a series with no known value is left out, as is a position without its other half"
  (let ([d (derived (run '(0 10) '(power (#f #f)) '(latitude (50 50))))])
    (check-equal? '(#f #f) (list (series d 'power) (series d 'latitude)))))

(test "a heart rate of 0 is none, so a given average of 0 is worked out without the zeros"
  (let ([d (derived (cons '(figures (average-heart-rate . 0)) (run '(0 10 20) '(heart-rate (0 100 0)))))])
    (check-equal? '(#f 100. #f) (series d 'heart-rate))
    (check-equal? 100. (figure d 'average-heart-rate)))
  (check-equal? 140.
    (figure (derived (cons '(figures (average-heart-rate . 140)) (run '(0 10) '(heart-rate (100 100))))) 'average-heart-rate)))

(test "one sample has no time and no speed"
  (let ([d (derived (run '(0) '(distance (0)) '(heart-rate (90))))])
    (check-equal? '(0. 0. 0. 90.) (figures d 'elapsed-time 'timer-time 'moving-time 'average-heart-rate))
    (check-equal? '(#f #f) (list (series d 'speed) (figure d 'average-speed)))))

(test "without distance or position the moving time is the timer's and there is no distance"
  (let ([d (derived (run '(0 10 20) '(heart-rate (90 90 90))))])
    (check-equal? '(20. 20. #f #f) (figures d 'timer-time 'moving-time 'distance 'average-speed))))

(test "distance from positions goes on across stretches without the ground between them"
  (let* ([d (derived (run '(0 10 100 110) '(latitude (50 50.001 50.009 50.010)) '(longitude (10 10 10 10)) '(stretch (0 0 1 1))))]
         [metres (series d 'distance)])
    (check-equal? 0. (car metres))
    (check (< 110 (cadr metres) 112))
    (check (= (caddr metres) (cadr metres)))
    (check (< 221 (cadddr metres) 224))))

(test "the file's speed is used only where there is no distance"
  (check-equal? '(3. 3.) (series (derived (run '(0 10) '(distance (0 30)) '(speed (9 9)))) 'speed))
  (check-equal? '(9. 9.) (series (derived (run '(0 10) '(speed (9 9)))) 'speed)))

(test "a pool swim's moving time is the timer's"
  (let ([d (derived (recording 'pool-swimming '(0 10 20 30 40) '(distance (0 25 25 25 50))))])
    (check-equal? '(40. 40.) (figures d 'timer-time 'moving-time))))

(test "average speed is distance over moving time, whatever the file says"
  (check-equal? 3.
    (figure (derived (cons '(figures (average-speed . 9) (moving-time . 1))
                       (run '(0 10 20) '(distance (0 30 60)))))
      'average-speed))
  (check-equal? 9.
    (figure (derived (cons '(figures (average-speed . 9)) (run '(0 10 20)))) 'average-speed)))

(test "a given 0 counts as not given, but a climb and a descent of 0 are given"
  (let ([d (derived (cons '(figures (distance . 0) (climb . 0) (descent . 0) (energy . 0) (strokes . 0) (elapsed-time . 0))
                      (run '(0 10) '(distance (0 30)) '(altitude (0 50)))))])
    (check-equal? '(30. 0. 0. #f #f 10.) (figures d 'distance 'climb 'descent 'energy 'strokes 'elapsed-time))))

(test "timer time is never more than elapsed time"
  (check-equal? 8.
    (figure (derived (cons '(figures (elapsed-time . 8) (timer-time . 100)) (run '(0 10)))) 'timer-time)))

(test "power's mean counts its zeros, and cadence's does not"
  (let ([d (derived (run '(0 10 20) '(power (0 200 0)) '(cadence (0 80 0))))])
    (check-equal? '(100. 80.) (figures d 'average-power 'average-cadence))))

(define (lap d i name) (cond [(assq name (list-ref (derived-laps d) i)) => cdr] [else #f]))

(test "laps take their part of distance, time and moving time, and add up to the whole"
  (let ([d (derived (cons '(laps ((start . 0)) ((start . 25)) ((start . 75)))
                      (run times `(distance (0 30 60 90 120 120 150 180)) `(heart-rate ,hearts))))])
    (check-equal? '(25. 50. 45.) (map (lambda (i) (lap d i 'elapsed-time)) '(0 1 2)))
    (check-equal? '(75. 45. 60.) (map (lambda (i) (lap d i 'distance)) '(0 1 2)))
    (check-equal? '(25. 15. 20.) (map (lambda (i) (lap d i 'timer-time)) '(0 1 2)))
    (check-equal? '(25. 15. 20.) (map (lambda (i) (lap d i 'moving-time)) '(0 1 2)))
    (check-equal? '(100. 100. 160.) (map (lambda (i) (lap d i 'average-heart-rate)) '(0 1 2)))
    (check-equal? (figure d 'distance) (apply + (map (lambda (i) (lap d i 'distance)) '(0 1 2))))))

(test "a lap's given figures are used, and its climb starts anew"
  (let ([d (derived (cons '(laps ((start . 0) (elapsed-time . 20) (distance . 7)) ((start . 20)))
                      (run '(0 10 20 30 40) '(distance (0 30 60 90 120)) '(altitude (0 5 10 15 20)))))])
    (check-equal? '(7. 60.) (list (lap d 0 'distance) (lap d 1 'distance)))
    (check-equal? '(5. 5.) (list (lap d 0 'climb) (lap d 1 'climb)))))

(test "a lap told shorter than the way to the next lap runs to its start"
  (let ([d (derived (cons '(laps ((start . 0) (elapsed-time . 40) (timer-time . 40) (distance . 120)) ((start . 100) (elapsed-time . 20)))
                      (run times '(distance (0 30 60 90 120 120 150 180)))))])
    (check-equal? '(100. 20.) (map (lambda (i) (lap d i 'elapsed-time)) '(0 1)))
    (check-equal? '(40. 40. 3.) (map (lambda (name) (lap d 0 name)) '(timer-time moving-time average-speed)))))

(test "power is weighted by its fourth power over half minutes, where there is some each second"
  (let* ([times (iota 121)] [with-power (lambda (watts) (figure (derived (run times `(power ,(map watts times)))) 'weighted-power))])
    (check-equal? 200. (with-power (lambda (t) 200)))
    (check (< 200 (with-power (lambda (t) (if (< t 60) 100 300))) 300))
    (check-equal? #f (with-power (lambda (t) (and (even? t) 200))))
    (check-equal? #f (figure (derived (run '(0 10 20 30) '(power (200 200 200 200)))) 'weighted-power))))

(test "a recording with no samples needs its elapsed time"
  (check-equal? 60. (figure (derived '((sport . strength) (start . 0) (figures (elapsed-time . 60)))) 'elapsed-time))
  (check-raises (lambda (c) (equal? no-times (condition-message c)))
    (derived '((sport . strength) (start . 0))))
  (check-raises (lambda (c) (equal? no-times (condition-message c)))
    (derived (run `(#f) '(heart-rate (90))))))

(test "ground the file's distance gains between stretches is left out of the average speed"
  (let ([d (derived (cons '(laps ((start . 0)) ((start . 80)))
                      (run '(0 1 2 3 4 5 6 7 8 9 10 80 81 82 83 84 85 86 87 88 89 90)
                        '(distance (0 3 6 9 12 15 18 21 24 27 30 240 243 246 249 252 255 258 261 264 267 270)))))])
    (check-equal? '(270. 20. 3.) (figures d 'distance 'moving-time 'average-speed))
    (check-equal? '(3. 3.) (map (lambda (i) (lap d i 'average-speed)) '(0 1)))))

(define (noise sigma)
  (* sigma (sqrt (* -2 (log (- 1 (random 1.0))))) (cos (* 2 3.141592653589793 (random 1.0)))))

(define metres-a-degree (/ (* 6371000 3.141592653589793) 180))

;; A run north at 3 m/s with STANDING seconds stood after 600 s of it, on a
;; receiver whose positions scatter by SIGMA metres.
(define (run-and-stand sigma standing)
  (random-seed 7)
  (let* ([times (iota (+ 1200 standing 1))]
         [north (lambda (t) (* 3 (cond [(< t 600) t] [(< t (+ 600 standing)) 600] [else (- t standing)])))]
         [latitude (map (lambda (t) (+ 50 (/ (+ (north t) (noise sigma)) metres-a-degree))) times)]
         [longitude (map (lambda (t) (+ 10 (/ (noise sigma) (* metres-a-degree (cos (/ (* 50 3.141592653589793) 180)))))) times)])
    (derived (run times `(latitude ,latitude) `(longitude ,longitude)))))

(test "ten minutes standing still adds almost no distance or moving time, however the positions scatter"
  (for-each
    (lambda (sigma)
      (let ([with (run-and-stand sigma 600)] [without (run-and-stand sigma 0)])
        (check (< (- (list-ref (series with 'distance) 1200) (list-ref (series with 'distance) 600)) 40))
        (check (< (abs (- (figure with 'moving-time) (figure without 'moving-time))) 30))))
    '(0 1 3)))

(test "a silence of 70 s in a moving run is no pause where the file says when its timer stopped"
  (let* ([times (append (iota 100) (map (lambda (i) (+ 170 i)) (iota 100)))]
         [distance (map (lambda (t) (* 3 t)) times)]
         [timed (derived (cons '(timed . #t) (run times `(distance ,distance))))])
    (check-equal? 269. (figure timed 'moving-time))
    (check-equal? 3. (figure timed 'average-speed))
    (check-equal? 198. (figure (derived (run times `(distance ,distance))) 'moving-time)))
  (let ([stood (derived (cons '(timed . #t) (run '(0 1 2 72 73) '(distance (0 3 6 7 10)))))])
    (check-equal? '(0. 0. 0. 1. 1.) (series stood 'stretch))))

(define (climb-of height)
  (random-seed 11)
  (let ([times (iota 3601)])
    (figure (derived (run times `(altitude ,(map (lambda (t) (+ (height t) (noise 3))) times)))) 'climb)))

(test "noisy flat ground climbs next to nothing, and a noisy hill of 300 m still about 300 m"
  (check (< (climb-of (lambda (t) 100)) 15))
  (check (< 270 (climb-of (lambda (t) (+ 100 (* 300 (/ (min t (- 3600 t)) 1800))))) 330)))
