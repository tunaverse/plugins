(library (routes geometry)
  (export distance-to-segment line-length simplify)
  (import (chezscheme))

  (define metres-per-degree 111195.0)
  (define radians (/ (acos -1.0) 180.0))

  ;; Metres east and north of ORIGIN, flat enough over a stretch.
  (define (%plane origin position)
    (let ([scale (* metres-per-degree (cos (* radians (cdr origin))))])
      (values (* scale (- (car position) (car origin)))
              (* metres-per-degree (- (cdr position) (cdr origin))))))

  (define (distance-to-segment p a b)
    "Returns the metres from the position P to the segment from A to B."
    (let-values ([(bx by) (%plane a b)] [(px py) (%plane a p)])
      (let* ([along (+ (* bx bx) (* by by))]
             [t (if (> along 0) (max 0 (min 1 (/ (+ (* px bx) (* py by)) along))) 0)]
             [dx (- px (* t bx))] [dy (- py (* t by))])
        (sqrt (+ (* dx dx) (* dy dy))))))

  (define (line-length longitude latitude)
    (let loop ([i 1] [total 0.0])
      (if (fx< i (flvector-length longitude))
          (let-values ([(x y) (%plane (cons (flvector-ref longitude (fx- i 1)) (flvector-ref latitude (fx- i 1)))
                                (cons (flvector-ref longitude i) (flvector-ref latitude i)))])
            (loop (fx+ i 1) (+ total (sqrt (+ (* x x) (* y y))))))
          total)))

  ;; Ramer, Douglas and Peucker's, over a stack since a recorded line runs to
  ;; many thousands of points.
  (define (simplify positions tolerance)
    "Returns the indices of the vector POSITIONS that keep its line within TOLERANCE metres, in order."
    (let ([n (vector-length positions)])
      (if (< n 3)
          (iota n)
          (let ([kept (make-vector n #f)])
            (vector-set! kept 0 #t)
            (vector-set! kept (- n 1) #t)
            (let loop ([stack (list (cons 0 (- n 1)))])
              (when (pair? stack)
                (let ([from (car (car stack))] [to (cdr (car stack))])
                  (let find ([i (+ from 1)] [far #f] [most tolerance])
                    (if (< i to)
                        (let ([d (distance-to-segment (vector-ref positions i) (vector-ref positions from) (vector-ref positions to))])
                          (if (> d most) (find (+ i 1) i d) (find (+ i 1) far most)))
                        (begin
                          (when far (vector-set! kept far #t))
                          (loop (if far (cons* (cons from far) (cons far to) (cdr stack)) (cdr stack)))))))))
            (filter (lambda (i) (vector-ref kept i)) (iota n)))))))
