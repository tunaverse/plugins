#!tuna
(import (tuna) (test) (buffers) (document) (syntax) (chez-scheme) (syntax-test) (syntax-test edits)
        (chez-scheme-test scheme-buffers))

(define scheme-buffer chez-scheme-test/scheme-buffers:scheme-buffer)

(define fragments
  '("(define (f x)\n  (let ([y (g x \"s\")])\n" "    #;(skip me) (h '(a . b) #(1 2) y)))\n"
    "(define-syntax m\n  (syntax-rules ()\n" "    [(_ a) (list a #\\x \"t\\\"u\")]))\n" "(f (m 1) ; note (\n   [2 3])\n"))

(define pieces '("a" "(" ")" "[" "]" "\"" ";" " " "#" "#|" "|#" "\\" "'" "\n" "\n  " "\n(" " \n("))

(define (answers b position) (map (lambda (question) (question b position)) syntax-test/edits:questions))

(test "after any edits, the questions answer as they do for a buffer holding the same text afresh"
  (syntax-test/edits:check-lexemes fragments pieces (lambda (text) (scheme-buffer "edited.ss" text))))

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
