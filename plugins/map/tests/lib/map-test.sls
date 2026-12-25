#!tuna
(plugin map-test)
(import (buffers) (document) (layout) (map))

(define (stretch from to)
  (map (lambda (i)
         (let ([angle (/ (* (+ from i) 6.283185307179586) 200)])
           (cons (+ 10.0 (* 0.02 (cos angle))) (+ 50.0 (* 0.012 (sin angle))))))
       (iota (- to from))))

(define (loop-track)
  (map:track (list (stretch 0 101) (stretch 140 201))))

(define west '(9.97 50.0 "w"))

(define east '(10.03 50.0 "e"))

(define (end-of buffer)
  (- (document:length (buffers:document buffer)) 1))

(define (add! buffer)
  (let ([m (map:make buffer)])
    (buffers:insert! buffer (end-of buffer) (map:atom m))
    (buffers:insert! buffer (end-of buffer) "\n")
    (map:set-tracks! m (list (loop-track)))
    (map:set-points! m (list west east))
    m))

(define (atom-position buffer)
  (let ([doc (buffers:document buffer)])
    (find (lambda (p) (let ([t (document:token doc p)]) (and (document:node? t) (document:atom? t))))
          (iota (document:length doc)))))

(define (show!)
  (let* ([b (buffers:make (buffers:free-name "*map*") "A made-up walk\n")]
         [m (add! b)])
    (buffers:insert! b (end-of b) "below\n")
    (layout:switch-to-buffer b)
    (values b m)))
