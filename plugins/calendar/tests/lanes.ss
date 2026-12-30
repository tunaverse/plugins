#!tuna
(import (tuna) (test) (property) (calendar lanes))

(define (end-of interval) (max (cdr interval) (+ (car interval) 15)))

(define (overlap? a b) (and (< (car a) (end-of b)) (< (car b) (end-of a))))

;; A group as a list of its depth, its lanes and, for each box, its interval's
;; index, lane, span and whether it is bare.
(define (placed intervals)
  (map (lambda (g)
         (list (calendar/lanes:group-depth g) (calendar/lanes:group-lanes g)
           (map (lambda (b)
                  (list (calendar/lanes:box-index b) (calendar/lanes:box-lane b) (calendar/lanes:box-span b)
                    (calendar/lanes:box-bare? b)))
             (calendar/lanes:group-boxes g))))
    (calendar/lanes:groups intervals)))

(test "events that start together stand side by side, and one alone takes the column"
  (check-equal? '((0 2 ((0 0 1 #f) (1 1 1 #f)))) (placed '((600 . 660) (615 . 690))))
  (check-equal? '((0 1 ((0 0 1 #f))) (0 1 ((1 0 1 #f)))) (placed '((600 . 660) (660 . 720))))
  (check-equal? '((0 2 ((0 0 1 #f) (1 1 1 #f) (2 1 1 #f)))) (placed '((600 . 720) (600 . 615) (615 . 660))))
  (check-equal? '((0 3 ((0 0 1 #f) (1 1 1 #f) (2 2 1 #f) (3 1 2 #f))))
    (placed '((600 . 720) (600 . 615) (600 . 615) (615 . 660)))))

(test "an event that starts half an hour or more into a longer one lies over it, a step further in"
  (check-equal? '((0 1 ((0 0 1 #t))) (1 1 ((1 0 1 #f)))) (placed '((540 . 1020) (570 . 630))))
  (check-equal? '((0 1 ((0 0 1 #f))) (1 1 ((1 0 1 #f)))) (placed '((540 . 1020) (600 . 660))))
  (check-equal? '((0 1 ((0 0 1 #f))) (1 1 ((1 0 1 #f))) (2 1 ((2 0 1 #f))))
    (placed '((540 . 1020) (780 . 960) (840 . 900)))))

(test "a box that a later one covers within 45 minutes of its start shows its title alone"
  (check-equal? '((0 1 ((0 0 1 #t))) (1 1 ((1 0 1 #f)))) (placed '((600 . 720) (644 . 700))))
  (check-equal? '((0 1 ((0 0 1 #f))) (1 1 ((1 0 1 #f)))) (placed '((600 . 720) (645 . 700)))))

(test "a column with room for K lanes leaves out the lanes past K-1 and counts them"
  (check-equal? '() (calendar/lanes:over 2))
  (check-equal? '(2 3 4 5) (calendar/lanes:over 6))
  (check-equal? '(2 3 4 5) (calendar/lanes:gone 6 4))
  (check-equal? '(2 3) (calendar/lanes:gone 6 2))
  (check-equal? '(2) (calendar/lanes:gone 6 1))
  (check-equal? '() (calendar/lanes:gone 6 0)))

;; The boxes a column with room for K lanes draws, as the stylesheet places
;; them: each a list of the interval, the order it is drawn in, and its left
;; and right edges in lanes of 1.25rem, in a column K of them wide.
(define (drawn intervals k)
  (let ([width (* k 5/4)])
    (apply append
      (map (lambda (g order)
             (let* ([lanes (calendar/lanes:group-lanes g)]
                    [out? (> lanes k)]
                    [shown (if out? (- k 1) lanes)]
                    [in (* 3/4 (calendar/lanes:group-depth g))]
                    [size (/ (- width in (if out? 3/2 0)) shown)])
               (filter values
                 (map (lambda (b)
                        (let ([lane (calendar/lanes:box-lane b)])
                          (and (< lane shown)
                               (let ([left (+ in (* lane size))])
                                 (list (list-ref intervals (calendar/lanes:box-index b)) order left
                                   (+ left (* (min (calendar/lanes:box-span b) (- shown lane)) size)))))))
                   (calendar/lanes:group-boxes g)))))
        (calendar/lanes:groups intervals) (iota (length (calendar/lanes:groups intervals)))))))

(define (covers? above below)
  (let ([a (car above)] [b (car below)])
    (and (< (car a) (min (+ (car b) 30) (end-of b))) (< (car b) (end-of a))
         (< (caddr above) (cadddr below)) (< (caddr below) (cadddr above)))))

(define (intervals-of seeds)
  (map (lambda (seed) (let ([start (mod seed 1200)]) (cons start (+ start (mod (div seed 1200) 200))))) seeds))

(test "no box covers another's first half hour, however many lanes a column has room for"
  (check-property ([seeds (list-of (integer-in 0 1000000) 0 30)])
    (let ([intervals (intervals-of seeds)])
      (for-each
        (lambda (k)
          (let ([boxes (drawn intervals k)])
            (check (for-all (lambda (below)
                              (not (exists (lambda (above)
                                             (and (not (eq? above below))
                                                  (or (> (cadr above) (cadr below))
                                                      ;; Side by side in one group, neither
                                                      ;; may take any of the other's width.
                                                      (and (= (cadr above) (cadr below))
                                                           (overlap? (car above) (car below))))
                                                  (covers? above below)))
                                   boxes)))
                     boxes))))
        '(3 4 5 6 8 10 14 24)))))

(test "whole days take the first row free of the days they cover"
  (check-equal? '(0 1 0 1 2) (calendar/lanes:rows '((0 . 3) (1 . 2) (3 . 4) (2 . 4) (2 . 3)))))
