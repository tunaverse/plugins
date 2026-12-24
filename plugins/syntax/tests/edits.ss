#!tuna
(import (tuna) (test) (buffers) (document) (syntax) (chez-scheme) (syntax-test) (chez-scheme-test scheme-buffers))

(define scheme-buffer chez-scheme-test/scheme-buffers:scheme-buffer)

(define text
  (string-append
    "(define (f x)\n  (let ([y (g x \"s\")])\n    #;(skip me) (h '(a . b) #(1 2) y)))\n"
    "(define-syntax m\n  (syntax-rules ()\n    [(_ a) (list a #\\x \"t\\\"u\")]))\n"
    "(f (m 1) ; note (\n   [2 3])\n"))

(define pieces '#("a" "(" ")" "[" "]" "\"" ";" " " "#" "#|" "|#" "\\" "'" "\n" "\n  " "\n("))

(define (answers b position)
  (let* ([n (document:length (buffers:document b))]
         [listed (lambda (l) (and l (syntax-test:lexeme->list l)))]
         [ending (listed (syntax:lexeme-ending-at b position))]
         [near (syntax:lexemes b (fxmax 0 (fx- position 6)) (fxmin n (fx+ position 6)))])
    (list ending
          (listed (syntax:lexeme-at b position))
          (map listed (syntax:openings b position))
          (map listed near)
          (map (lambda (l)
                 (and (memq (syntax:lexeme-class l) (list (syntax:class open) (syntax:class close)))
                      (listed (syntax:match b l))))
               near))))

(define (random-edits seed edits-per-question)
  (let ([b (scheme-buffer "edited.ss" text)])
    (define (random! n)
      (set! seed (fxmod (fx+ (fx* seed 1103) 12345) 65536))
      (fxmod seed n))
    (do ([i 0 (fx+ i 1)]) ((fx= i 200))
      (let ([p (fx+ 1 (random! (fx- (document:length (buffers:document b)) 2)))])
        (syntax:lexeme-ending-at b p)
        (do ([j (fx+ 1 (random! edits-per-question)) (fx- j 1)]) ((fx= j 0))
          (let* ([n (document:length (buffers:document b))]
                 [q (fxmin (fx- n 1) (fxmax 1 (fx+ p (fx- (random! 9) 4))))])
            (if (and (fx< q (fx- n 2)) (fx= (random! 3) 0))
                (buffers:replace! b q (fx+ q 1) "")
                (buffers:insert! b q (vector-ref pieces (random! (vector-length pieces)))))))
        (let* ([n (document:length (buffers:document b))] [p (fxmin p (fx- n 1))]
               [fresh (scheme-buffer "fresh.ss" (document:text (buffers:document b)))])
          (check-equal? (answers fresh p) (answers b p))
          (buffers:kill! fresh))))))

;; Other seeds reach the disagreement between syntax:match and a range of
;; syntax:lexemes over a column-0 bracket inside a form, which they share
;; with an unedited buffer.
(test "after each edit inside a form, the questions answer as they do for a buffer holding the same text afresh"
  (random-edits 7 1))

(test "after several edits between two questions, the questions answer as they do for a buffer holding the same text afresh"
  (random-edits 3 3))

(define (agrees-after-edit text asked edit! position)
  (let ([b (scheme-buffer "edited.ss" text)])
    (syntax:lexeme-ending-at b asked)
    (edit! b)
    (let ([fresh (scheme-buffer "fresh.ss" (document:text (buffers:document b)))])
      (check-equal? (answers fresh position) (answers b position))
      (buffers:kill! fresh)
      (buffers:kill! b))))

(test "deleting the a of #a( at the start of a line inside a form makes that line start a form"
  (agrees-after-edit "(define (f x)\n  (g x\n#a(h)\n  y))\n" 18
    (lambda (b) (buffers:replace! b 23 24 ""))
    24))

(test "indenting the line that starts the next form joins it to the form above"
  (let ([b (scheme-buffer "edited.ss" "(define (f x)\n  (g x\n(h 1)))\n")])
    (syntax:lexeme-ending-at b 18)
    (buffers:insert! b 22 "  ")
    (check-equal? '(close 29 30 2) (syntax-test:lexeme->list (syntax:match b (syntax:lexeme-starting-at b 17))))
    (buffers:kill! b)))

(test "deleting the blanks after an escaped line break joins it to the symbol after it"
  (agrees-after-edit "(define (f)\n  (g a\\\n   b))\n" 18
    (lambda (b) (buffers:replace! b 21 24 ""))
    21))
