#!tuna
(import (tuna) (test) (buffers) (syntax-highlighting-test) (syntax-highlighting-test groups))

(define (grouped text) (syntax-highlighting-test:marked (buffers:free-name "groups") text syntax-highlighting-test/groups:mode))

(define (texts-after text start end new)
  (let ([b (grouped text)])
    (syntax-highlighting-test/groups:texts b)
    (buffers:replace! b start end new)
    (syntax-highlighting-test/groups:texts b)))

(test "an edit in a span that holds others sets it again with every span it holds"
  (check-equal? '("(ax (b) (c))" "(b)" "(c)") (texts-after "(a (b) (c))\n" 3 3 "x"))
  (check-equal? '("(a (b) (c)x)" "(b)" "(c)") (texts-after "(a (b) (c))\n" 11 11 "x"))
  (check-equal? '("(a (b (cx) d) (e))" "(b (cx) d)" "(cx)" "(e)") (texts-after "(a (b (c) d) (e))\n" 9 9 "x")))

(test "a span that goes leaves no part of itself past the last one it held"
  (check-equal? '("(b)" "(c)") (texts-after "(a (b) c d)\n(c)\n" 1 2 ""))
  (check-equal? '("(b)" "(c)") (texts-after "(a (b) c d)\n(c)\n" 11 12 "")))
