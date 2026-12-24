#!tuna
(plugin (saved-test converted))
(import (saved))

(define %converters '())

(define (converters) (reverse %converters))

(define (number->words n)
  (set! %converters (cons (get-thread-id) %converters))
  (case n
    [(1) '("one")]
    [(2) '("two")]
    [(3) (list car)]
    [else (error 'number->words "a number with no word" n)]))

(define (words->number words)
  (cond
    [(assoc words '((("one") . 1) (("two") . 2) (("pair") . 2) (("half") . 1/2))) => cdr]
    [else (error 'words->number "not a number's word" words)]))

(saved:define-saved read-back 1 fixnum? number->words words->number)
(saved:define-saved unconverted 1 fixnum? number->words words->number)
(saved:define-saved wrong 1 fixnum? number->words words->number)
(saved:define-saved set 1 fixnum? number->words words->number)
