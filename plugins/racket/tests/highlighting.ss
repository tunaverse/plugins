#!tuna
(import (tuna) (test) (racket) (treesit-install-test installed))

(test "Racket is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become racket:mode
    "#lang racket/base\n;; Greets.\n(define (greet name)\n  (string-append \"hi \" name #\\! #:x 42 #t))\n"
    '(("#lang " keyword) ("racket/base" (variable.builtin keyword)) (";; Greets." comment) ("define" keyword)
      ("greet" function) ("string-append" function.builtin) ("\"hi \"" string) ("#\\!" character) ("#:x" string.special.symbol)
      ("42" number) ("#t" boolean))))
