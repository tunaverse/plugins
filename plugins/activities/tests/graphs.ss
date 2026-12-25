#!tuna
(import (tuna) (test) (activities graphs) (activities route))

(define missing +nan.0)

(define (samples n . series)
  (cons (cons 'time (list->flvector (map inexact (iota n)))) series))

(define (list->flvector items)
  (let ([v (make-flvector (length items))])
    (let loop ([i 0] [items items]) (if (null? items) v (begin (flvector-set! v i (inexact (car items))) (loop (+ i 1) (cdr items)))))))

(define (listed v) (map (lambda (i) (flvector-ref v i)) (iota (flvector-length v))))

(define (value-of thinned name) (listed (cdr (assq name (thinned-values thinned)))))

(test "samples are thinned to means, no group going across a break"
  (let ([thinned (thin (samples 7 (cons 'stretch (list->flvector '(0 0 0 1 1 1 1))) (cons 'power (list->flvector (list 10 20 30 40 missing 60 70)))) 4)])
    (check-equal? '(15. 30. 40. 65.) (value-of thinned 'power))
    (check-equal? '(0. 2. 3. 5.) (listed (thinned-time thinned)))
    (check-equal? '(0. 0. 1. 1.) (listed (thinned-stretch thinned)))))

(test "a distance holds where it is missing, never goes back, and is none where nothing moved"
  (check-equal? '(0. 5. 5. 5. 9.) (listed (thinned-distance (thin (samples 5 (cons 'distance (list->flvector (list missing 5 missing 4 9)))) 9))))
  (check-equal? #f (thinned-distance (thin (samples 3 (cons 'distance (list->flvector '(0 0 0)))) 9))))

(test "a value is steadied by those near it in time and in its stretch"
  (let ([thinned (thin (samples 5 (cons 'stretch (list->flvector '(0 0 0 1 1))) (cons 'speed (list->flvector '(1 2 6 10 20)))) 9)])
    (check-equal? '(1.5 3. 4. 15. 15.) (listed (smoothed (cdr (assq 'speed (thinned-values thinned))) thinned 1.0)))))

(define (both-paths along heights low high stretch) (call-with-values (lambda () (paths (list->flvector along) (list->flvector heights) low high stretch)) list))

(test "a graph is drawn in steps, and its area down to the foot"
  (check-equal? '("M0 400l500-200 500-200" "M0 400V400l500-200 500-200V400Z") (both-paths '(0 1 2) '(0 5 10) 0.0 10.0 #f)))

(test "a graph breaks where a value is missing and where the recording did"
  (check-equal? "M0 400l250-400M750 0l250 400" (car (both-paths '(0 1 2 3 4) (list 0 1 missing 1 0) 0.0 1.0 #f)))
  (check-equal? "M0 400l250-400M500 0l250 0 250 0" (car (both-paths '(0 1 2 3 4) '(0 1 1 1 1) 0.0 1.0 (list->flvector '(0 0 1 1 1))))))

(test "values that fall on one place are drawn as their mean, and one alone as a point"
  (check-equal? "M0 200l1000 200" (car (both-paths '(0 0.1 1000) '(0 1 0) 0.0 1.0 #f)))
  (check-equal? "M0 400h1" (car (both-paths '(0 1) (list 0 missing) 0.0 1.0 #f))))

(define (range . arguments) (call-with-values (lambda () (apply value-range arguments)) (lambda (low high) (list low high))))

(test "a graph spans its values with room, leaves the odd ones out, and is never too fine"
  (check-equal? '(-8. 108.) (range (map inexact (iota 101)) 0 1 1.0 #f))
  (check-equal? '(0. 108.) (range (map inexact (iota 101)) 0 1 1.0 #t))
  (check-equal? '(88.4 111.6) (range '(100. 100. 100.) 0 1 20.0 #f))
  (check (< (cadr (range (cons 1000. (map (lambda (i) 10.) (iota 999))) 0 0.99 5.0 #f)) 20)))

(test "lines go across at round values in the reader's unit, never at the edges"
  (check-equal? '(120. 140. 160.) (map inexact (levels 100.0 180.0 1)))
  (check-equal? '(100. 200.) (map (lambda (v) (exact->inexact (round (/ v 0.3048)))) (levels 0.0 80.0 (/ 1 0.3048)))))

(test "lines for a pace are even seconds, with room between them"
  (check-equal? '(300. 360.) (map (lambda (speed) (round (/ 1000 speed))) (pace-levels 2.5 4.0 1000.0))))

(test "marks along an axis are no more than there is room for"
  (check-equal? '((1/5 . 2) (2/5 . 4) (3/5 . 6) (4/5 . 8)) (ticks 10 '(1 2 5) 5)))

(test "pauses are where the recording broke, and lost spans where the position was missing for long"
  (let ([thinned (thin (list (cons 'time (list->flvector '(0 10 20 100 110 120))) (cons 'stretch (list->flvector '(0 0 0 1 1 1)))
                             (cons 'latitude (list->flvector (list 50 missing 50 missing missing missing))) (cons 'longitude (list->flvector '(10 10 10 10 10 10)))
                             (cons 'distance (list->flvector '(0 10 20 20 30 40)))) 9)])
    (check-equal? '((20. 100. 20.)) (map (lambda (p) (list (pause-start p) (pause-end p) (pause-distance p))) (pauses thinned)))
    (check-equal? '((3 . 5)) (lost-spans thinned 20))
    (check-equal? '(25. 105.) (list (distance-at thinned 105.) (time-at thinned 25.)))))

(define (on-line n f) (list->flvector (map f (iota n))))

(test "a route keeps its corners and its shape, whatever its size"
  (let ([square (lambda (side) (route-path (on-line 101 (lambda (i) (* side (cond [(< i 25) 0] [(< i 50) (/ (- i 25) 25)] [(< i 75) 1] [else (- 1 (/ (- i 75) 25))]))))
                                 (on-line 101 (lambda (i) (* side (cond [(< i 25) (/ i 25)] [(< i 50) 1] [(< i 75) (- 1 (/ (- i 50) 25))] [else 0]))))))])
    (check-equal? "M85 205l190 0 0 -190 -190 0 0 190 " (square 0.01))
    (check-equal? (square 0.01) (square 0.02))))

(test "too few positions, or a device lying still, show no route"
  (check-equal? #f (route-path (on-line 19 (lambda (i) i)) (on-line 19 (lambda (i) i))))
  (check-equal? #f (route-path (on-line 100 (lambda (i) (+ 50 (/ i 1000000)))) (on-line 100 (lambda (i) 10))))
  (check-equal? #f (route-path (on-line 100 (lambda (i) missing)) (on-line 100 (lambda (i) 10)))))
