(library (brouter tiles)
  (export distance position? tile-name line-samples tiles-of-line tiles-near)
  (import (chezscheme))

  (define earth-radius 6371000.0)
  (define radians (/ (acos -1.0) 180.0))

  (define (position? v)
    (and (pair? v) (real? (car v)) (real? (cdr v))
         (<= -180 (car v) 180) (<= -90 (cdr v) 90)))

  (define (distance a b)
    (let* ([lat-a (* radians (inexact (cdr a)))]
           [lat-b (* radians (inexact (cdr b)))]
           [x (sin (/ (- lat-b lat-a) 2.0))]
           [y (sin (/ (* radians (- (inexact (car b)) (car a))) 2.0))]
           [h (+ (* x x) (* (cos lat-a) (cos lat-b) y y))])
      (* 2.0 earth-radius (asin (min 1.0 (sqrt h))))))

  (define (%side value positive negative)
    (let ([degrees (* 5 (exact (floor (/ value 5))))])
      (format "~a~a" (if (< degrees 0) negative positive) (abs degrees))))

  (define (tile-name position)
    "Returns the name of the 5-degree map area holding POSITION, such as W110_N40."
    (format "~a_~a" (%side (car position) "E" "W") (%side (cdr position) "N" "S")))

  (define (%unique names)
    (let loop ([names names] [out '()])
      (cond
        [(null? names) (reverse out)]
        [(member (car names) out) (loop (cdr names) out)]
        [else (loop (cdr names) (cons (car names) out))])))

  ;; A route between two points may cross an area that holds neither.
  (define (%between a b)
    (let ([steps (max 1 (exact (ceiling (/ (max (abs (- (car b) (car a))) (abs (- (cdr b) (cdr a)))) 0.05))))])
      (map (lambda (i)
             (let ([t (/ (inexact i) steps)])
               (cons (+ (car a) (* t (- (car b) (car a)))) (+ (cdr a) (* t (- (cdr b) (cdr a)))))))
        (iota (+ steps 1)))))

  (define (line-samples positions)
    "Returns POSITIONS with the positions between them, along the straight lines, 0.05 degrees apart at most."
    (if (or (null? positions) (null? (cdr positions)))
        positions
        (let loop ([rest positions])
          (if (null? (cdr rest))
              '()
              (append (%between (car rest) (cadr rest)) (loop (cdr rest)))))))

  (define (tiles-of-line positions)
    "Returns the names of the areas that the straight lines through POSITIONS cross."
    (%unique (map tile-name (line-samples positions))))

  ;; BRouter answers from the areas it has: near an edge, a way through the
  ;; area beside it is passed over without a word.
  (define (tiles-near positions degrees)
    "Returns the names of the areas within DEGREES of one of POSITIONS."
    (let ([table (make-hashtable string-hash string=?)])
      (for-each
        (lambda (p)
          (for-each
            (lambda (dx)
              (for-each
                (lambda (dy)
                  (hashtable-set! table
                    (tile-name (cons (max -180 (min 179.999 (+ (car p) dx))) (max -90 (min 89.999 (+ (cdr p) dy)))))
                    #t))
                (list (- degrees) 0 degrees)))
            (list (- degrees) 0 degrees)))
        positions)
      (vector->list (hashtable-keys table)))))
