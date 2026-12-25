#!tuna
(import (tuna) (test) (top graph))

(define (points . times-and-values)
  (let loop ([l times-and-values]) (if (null? l) '() (cons (cons (car l) (cadr l)) (loop (cddr l))))))

(define whole (linear-scale 100 100))

(test "readings an interval apart take a slot each, the newest the last"
  (check-equal? '#(#f 1 2 3) (time-slots (points 10 1 12 2 14 3) '() 14 2 4)))

(test "a reading some milliseconds early or late still takes its own slot"
  (check-equal? '#(1 2 3 4) (time-slots (points 10.02 1 11.97 2 14.1 3 16.0 4) '() 16.0 2 4)))

(test "a reading that came late leaves no hole: the slot before it is filled from both sides"
  (check-equal? '#(1 2 3 5) (time-slots (points 10 1 14 3 16 5) '() 16 2 4)))

(test "slots across a break stay empty"
  (check-equal? '#(1 #f #f 5) (time-slots (points 10 1 16 5) '(15.5) 16 2 4)))

(test "two readings in one slot, taken before the interval was made longer, show the higher"
  (check-equal? '#(#f 7 3) (time-slots (points 10 7 11 2 14 3) '() 14 4 3)))

(test "a reading older than the graph still draws the line that leaves its left edge"
  (check-equal? '#(3 4 5) (time-slots (points 4 0 14 5) '() 14 2 3)))

(test "after the last reading its value goes on"
  (check-equal? '#(#f 1 2 2) (time-slots (points 10 1 12 2) '() 14 2 4)))

(test "a history has the slots of its limit, halved while it fits and fifteen are left"
  (check-equal? 18 (span-for (points 10 1 12 1 14 1) 14 2 150))
  (check-equal? 15 (span-for '() 14 2 60))
  (check-equal? 37 (span-for (points 0 1 36 1) 36 2 150))
  (check-equal? 150 (span-for (points 0 1 200 1) 200 2 150))
  (check-equal? 150 (span-for (points 0 1 1000 1) 1000 2 150)))

(test "a linear scale rounds to a height and keeps inside it"
  (check-equal? '(0 0 13 100 100) (map whole '(-5 0 12.6 100 250))))

(test "a logarithmic scale gives each tenfold the same height, one under its foot and nothing under the least it shows"
  (let ([scale (logarithmic-scale 0.5 1 1000 30)])
    (check-equal? '(0 0 1 1 10 20 30 30) (map scale '(0 0.4 0.6 1 10 100 1000 5000)))))

(test "a scale's top is the least of the round ones with the room asked for above the peak"
  (check-equal? '(10 25 100 100) (map (lambda (peak) (round-top peak '(10 25 50 100) 0.95)) '(3 9.8 49 400)))
  (check-equal? 10 (round-top 10 '(10 25) 1)))

(test "a path starts and ends outside the picture and takes one step a reading"
  (check-equal? "M-3 109V90h1l1-10 1 5h5V109" (area-path '#(10 20 15) whole 100 #f #f)))

(test "a hanging path runs down from the top"
  (check-equal? "M-3 -9V10h1l1 10 1-5h5V-9" (area-path '#(10 20 15) whole 100 #t #f)))

(test "a fine path has its heights in tenths"
  (check-equal? "M-3 109V99.5h1l1-.5 1 1h5V109" (area-path '#(0.5 1 0) (linear-scale 100 1000) 100 #f #t)))

(test "a gap parts the path, and nothing read draws nothing"
  (check-equal? "M-3 109V90h1l1-10V109M1 109V70l1 0h5V109" (area-path '#(10 20 #f 30 30) whole 100 #f #f))
  (check-equal? "" (area-path '#(#f #f) whole 100 #f #f)))

(test "a process's bars stand at the newest end, with none for a reading that was not taken or shows nothing"
  (check-equal? "M5.5 12v-6M13.5 12v-12" (bars-path '(50 0 100) 4 (linear-scale 100 12) 12))
  (check-equal? "" (bars-path '(#f 0) 4 (linear-scale 100 12) 12)))
