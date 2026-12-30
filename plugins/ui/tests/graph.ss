#!tuna
(import (tuna) (test) (ui graph))

(define missing +nan.0)

(define (list->flvector items)
  (let ([v (make-flvector (length items))])
    (let loop ([i 0] [items items]) (if (null? items) v (begin (flvector-set! v i (inexact (car items))) (loop (+ i 1) (cdr items)))))))

(define (both-paths along heights low high stretch) (call-with-values (lambda () (ui/graph:paths (list->flvector along) (list->flvector heights) low high stretch)) list))

(test "a graph is drawn in steps, and its area down to the foot"
  (check-equal? '("M0 400l500-200 500-200" "M0 400V400l500-200 500-200V400Z") (both-paths '(0 1 2) '(0 5 10) 0.0 10.0 #f)))

(test "a graph breaks where a value is missing and where the recording did"
  (check-equal? "M0 400l250-400M750 0l250 400" (car (both-paths '(0 1 2 3 4) (list 0 1 missing 1 0) 0.0 1.0 #f)))
  (check-equal? "M0 400l250-400M500 0l250 0 250 0" (car (both-paths '(0 1 2 3 4) '(0 1 1 1 1) 0.0 1.0 (list->flvector '(0 0 1 1 1))))))

(test "values that fall on one place are drawn as their mean, and one alone as a point"
  (check-equal? "M0 200l1000 200" (car (both-paths '(0 0.1 1000) '(0 1 0) 0.0 1.0 #f)))
  (check-equal? "M0 400h1" (car (both-paths '(0 1) (list 0 missing) 0.0 1.0 #f))))

(test "lines go across at round values in the reader's unit, never at the edges"
  (check-equal? '(120. 140. 160.) (map inexact (ui/graph:levels 100.0 180.0 1)))
  (check-equal? '(100. 200.) (map (lambda (v) (exact->inexact (round (/ v 0.3048)))) (ui/graph:levels 0.0 80.0 (/ 1 0.3048)))))

(test "lines for a pace are even seconds, with room between them"
  (check-equal? '(300. 360.) (map (lambda (speed) (round (/ 1000 speed))) (ui/graph:pace-levels 2.5 4.0 1000.0))))

(test "marks along an axis are no more than there is room for"
  (check-equal? '((1/5 . 2) (2/5 . 4) (3/5 . 6) (4/5 . 8)) (ui/graph:ticks 10 '(1 2 5) 5)))
