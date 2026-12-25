#!tuna
(import (tuna) (test) (activities store) (activities reading) (activities text) (activities-test files) (options))

(activities-test/files:register! 1)

(define (each n f) (list->vector (map f (iota n))))

;; What the page is drawn from for a made-up activity of SPORT.
(define made 0)
(define (reading-of sport . series)
  (set! made (+ made 1))
  (let ([a (car (activities/store:outcome-activities
                  (activities/store:import-file!
                    (activities-test/files:write! (activities-test/files:path (format "~a.lst" made))
                      (list `((sport . ,sport) (start . ,(+ 1700000000 (* made 1000000))) (series ,@series)))))))])
    (activities/reading:work-out a (activities/store:samples a) (activities/store:laps a))))

;; N samples, one a second, at SPEED.
(define (moving sport n speed . more)
  (apply reading-of sport (cons 'time (each n (lambda (i) i))) (cons 'distance (each n (lambda (i) (* speed i)))) more))

(define (marks reading axis) (map (lambda (marks) (map cdr marks)) (cdr (assq axis (activities/reading:reading-ticks reading)))))

(test "marks a quarter apart are told to the hundredth"
  (check-equal? '("0.25" "0.5" "0.75" "1" "1.25" "1.5" "1.75") (car (marks (moving 'running 601 3.0) 'distance))))

(test "times with hours in them have fewer marks along the axis, and those of half a day fewer still"
  (check-equal? '(("10:00" "20:00" "30:00" "40:00" "50:00") ("15:00" "30:00" "45:00")) (marks (moving 'running 3590 3.0) 'time))
  (check-equal? '(("30:00" "1:00:00" "1:30:00" "2:00:00" "2:30:00") ("1:00:00" "2:00:00")) (marks (moving 'hiking 10700 1.0) 'time))
  (check-equal? '("1:30:00" "3:00:00") (cadr (marks (moving 'hiking 11001 1.0) 'time)))
  (check-equal? '(("3:00:00" "6:00:00" "9:00:00") ("4:00:00" "8:00:00")) (marks (moving 'hiking 42000 1.0) 'time)))

(define (lap-figure lap name) (cdr (assq name (activities/reading:lap-figures lap))))

(test "the kilometres counted of a very long file go from its first sample to its last"
  (let ([laps (activities/reading:reading-laps (moving 'running 40000 2.5))])
    (check-equal? 0 (exact (round (activities/reading:lap-from (car laps)))))
    (check (< (abs (- 1000 (lap-figure (car laps) 'distance))) 5))
    (check-equal? 39999 (exact (round (activities/reading:lap-to (car (reverse laps))))))))

(define (graph reading name) (find (lambda (g) (eq? name (activities/reading:graph-series g))) (activities/reading:reading-graphs reading)))

(define (level-texts reading name) (map cdr (activities/reading:graph-levels (graph reading name))))

(test "a series with values below zero is drawn whole"
  (check-equal? '("-10" "0") (level-texts (moving 'running 601 3.0 (cons 'grade (each 601 (lambda (i) (- (mod i 21) 13))))) 'grade)))

(test "a steady rower's pace is drawn steady, though the file's times are whole seconds"
  (let ([rowing (reading-of 'indoor-rowing (cons 'time (each 600 (lambda (i) (div (* 3 i) 2)))) (cons 'distance (each 600 (lambda (i) (* 6 i)))))])
    (check-equal? "fastest 2:03" (activities/reading:graph-most (graph rowing 'speed)))))
