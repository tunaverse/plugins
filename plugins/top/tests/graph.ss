#!tuna
(import (tuna) (test) (top graph))

(define (points . times-and-values)
  (let loop ([l times-and-values]) (if (null? l) '() (cons (cons (car l) (cadr l)) (loop (cddr l))))))

(define whole (linear-scale 100 100))

(test "readings an interval apart take a slot each, the newest the last"
  (check-equal? '#(#f 1 2 3) (time-slots (points 10 1 12 2 14 3) '() 14 2 4)))

(test "readings up to a quarter of a step closer together or half further apart take a slot each"
  (check-equal? '#(1 2 3 4) (time-slots (points 10.0 1 12.9 2 14.4 3 16.4 4) '() 16.4 2 4)))

(test "a missing reading leaves no hole: its slot is filled from both sides"
  (check-equal? '#(1 2 3 5) (time-slots (points 10 1 14 3 16 5) '() 16 2 4)))

(test "slots across a break stay empty"
  (check-equal? '#(1 #f #f 5) (time-slots (points 10 1 16 5) '(15.5) 16 2 4)))

(test "readings closer than the step take a slot for each step of time, which shows its first"
  (check-equal? '#(#f 1 3 5) (time-slots (points 10 1 11 2 12 3 13 4 14 5) '() 14 2 4)))

(test "a reading older than the graph still draws the line that leaves its left edge"
  (check-equal? '#(3 4 5) (time-slots (points 4 0 14 5) '() 14 2 3)))

(test "nothing is drawn after the last point, as when the source was read without it"
  (check-equal? '#(1 2 #f #f) (time-slots (points 10 1 12 2) '() 16 2 4)))

(test "readings that drift from the step take a slot each, however long"
  (check-equal? '#(597 598 599 600)
    (time-slots (map (lambda (i) (cons (+ 100 (* i 0.1007)) i)) (iota 601)) '() (+ 100 (* 600 0.1007)) 1/10 4)))

;; Whether NEW is OLD moved left by at most five slots, whatever comes in
;; at its end.
(define (moved-left? old new)
  (exists (lambda (k) (for-all (lambda (i) (equal? (vector-ref old (+ i k)) (vector-ref new i))) (iota (- (vector-length old) k))))
          (iota 6)))

(test "a new reading only ever moves what is drawn left, however early, late or missing readings are"
  ;; A step of 2: late, early, one and three missed, several in one step,
  ;; then each a little late.
  (let ([times '(100.0 102.0 104.9 105.9 108.1 109.2 112.0 116.1 124.0 126.0 126.3 126.5 126.9 128.2 130.4 132.6 134.8)])
    (define (drawn n)
      (let ([read (list-head times n)])
        (time-slots (map cons read (iota n)) '() (car (last-pair read)) 2 12)))
    (check (for-all (lambda (n) (moved-left? (drawn n) (drawn (+ n 1)))) (cdr (iota (length times)))))))

(test "a linear scale rounds to a height and keeps inside it"
  (check-equal? '(0 0 13 100 100) (map whole '(-5 0 12.6 100 250))))

(test "a logarithmic scale gives each tenfold the same height, one under its foot and nothing under the least it shows"
  (let ([scale (logarithmic-scale 0.5 1 1000 30)])
    (check-equal? '(0 0 1 1 10 20 30 30) (map scale '(0 0.4 0.6 1 10 100 1000 5000)))))

(test "a scale's top is the least of the round ones with the room asked for above the peak"
  (check-equal? '(10 25 100 100) (map (lambda (peak) (round-top peak '(10 25 50 100) 0.95)) '(3 9.8 49 400)))
  (check-equal? 10 (round-top 10 '(10 25) 1)))

(test "a path starts and ends outside the picture and takes one step a reading"
  (check-equal? "M-1 109V90h1l1-10 1 5h1V109" (area-path '#(10 20 15) whole 100 #f #f)))

(test "a hanging path runs down from the top"
  (check-equal? "M-1 -9V10h1l1 10 1-5h1V-9" (area-path '#(10 20 15) whole 100 #t #f)))

(test "a fine path has its heights in tenths"
  (check-equal? "M-1 109V99.5h1l1-.5 1 1h1V109" (area-path '#(0.5 1 0) (linear-scale 100 1000) 100 #f #t)))

(test "a gap parts the path, and nothing read draws nothing"
  (check-equal? "M-1 109V90h1l1-10V109M3 109V70l1 0h1V109" (area-path '#(10 20 #f 30 30) whole 100 #f #f))
  (check-equal? "" (area-path '#(#f #f) whole 100 #f #f)))

(test "a process's bars stand at the newest end, with none for a reading that was not taken or shows nothing"
  (check-equal? "M5.5 12v-6M13.5 12v-12" (bars-path '(50 0 100) 4 (linear-scale 100 12) 12))
  (check-equal? "" (bars-path '(#f 0) 4 (linear-scale 100 12) 12)))
