#!tuna
(import (tuna) (test) (test-user) (racket) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables)
        (comment) (comment-syntax) (sexp) (indentation) (options) (lsp) (treesit-test) (syntax-test) (sexp-test scene))

(define (in-racket marked keys)
  (sexp-test/scene:show-in! racket:mode marked)
  (test-user:press! keys)
  (sexp-test/scene:shown))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer racket:mode) (document:from-datum text)))))

(test "racket:mode derives from prog:mode, with the lighter Racket, and edits the language racket"
  (check-equal? (list racket:mode prog:mode) (modes:ancestry racket:mode))
  (check-equal? '("Racket" "racket") (list (modes:lighter racket:mode) (languages:of racket:mode))))

(test "the mode is chosen for .rkt, .rktd and .rktl files and a #! line naming racket"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (make-list 3 racket:mode)
                  (map (lambda (name) (auto-mode:by-file-name b name)) '("/p/main.rkt" "/p/info.rktd" "/p/x.rktl"))))
  (check-equal? racket:mode
                (auto-mode:by-interpreter (buffers:make (buffers:free-name "s") "#!/usr/bin/env racket\n") "s")))

(test "the grammar is tree-sitter-racket at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "racket")])
    (check-equal? (list "racket" url revision)
                  (list (languages:grammar-name racket:racket) (languages:grammar-url racket:racket)
                        (languages:grammar-commit racket:racket)))))

(test "a character literal takes one character, its name or its code"
  (check-equal? '((atom "#\\(") (atom "#\\)") (atom "#\\space") (atom "#\\a") (atom "1") (atom "#\\u03bb") (atom "#\\101")
                  (atom "#\\;") (atom "#\\\"") (atom "x"))
                (lexemes "#\\( #\\) #\\space #\\a1 #\\u03bb #\\101 #\\; #\\\" x")))

(test "strings, byte strings, regexps and here strings"
  (check-equal? '((string "\"a\\\"b\nc\"") (string "#\"b\"") (string "#rx\"(\"") (string "#px\"\\\\d\"") (string "#rx#\"a\""))
                (lexemes "\"a\\\"b\nc\" #\"b\" #rx\"(\" #px\"\\\\d\" #rx#\"a\""))
  (check-equal? '((open "(") (string "#<<END\n)(\nEND x\nEND") (close ")"))
                (lexemes "(#<<END\n)(\nEND x\nEND\n)")))

(test "|...| and \\ keep delimiters in a symbol, and #: starts a keyword"
  (check-equal? '((atom "|a b|") (atom "a\\ b") (atom "#:when") (atom "x|(|y") (atom "#%app"))
                (lexemes "|a b| a\\ b #:when x|(|y #%app")))

(test "; and nested #| |# comments, and #; comments out the datum after it"
  (check-equal? '((comment "#| a #| b |# ) |#") (open "(") (comment "#;(b \")\")") (atom "c") (comment "#;#;1 2")
                  (close ")") (comment "; (d"))
                (lexemes "#| a #| b |# ) |#(#;(b \")\") c #;#;1 2) ; (d"))
  (check-equal? '((comment "#! /bin/sh \\\nexec racket") (atom "a"))
                (lexemes "#! /bin/sh \\\nexec racket\na")))

(test "#hash( #s( #fx3( and #( open lists, #lang is one atom, and quoting marks are prefixes"
  (check-equal? '((atom "#lang racket/base") (prefix "#'") (open "#hash(") (close ")") (open "#s(") (close ")")
                  (open "#fx3(") (close ")") (prefix "#,@") (open "#(") (close ")") (prefix "`") (prefix ",@") (atom "x"))
                (lexemes "#lang racket/base\n#'#hash() #s() #fx3() #,@#() `,@x")))

(test "a closing bracket of another shape is mismatched, and text left open at its end is open-ended"
  (let ([v ((syntax:lexer racket:mode) (document:from-datum "(] \"a"))])
    (check-equal? '(#f #t #f) (map syntax:lexeme-mismatched? (vector->list v)))
    (check-equal? '(#f #f #t) (map syntax:lexeme-open-ended? (vector->list v)))))

(test "the sexp commands move over a form with brackets in its strings and characters"
  (check-equal? "(f #\\( \"(\" #rx\"[)]\")| y" (in-racket "|(f #\\( \"(\" #rx\"[)]\") y" "C-M-f"))
  (sexp-test/scene:show-in! racket:mode "^(f #| ) |# x) y" #\^ #\~)
  (test-user:press! "C-M-f")
  (check-equal? "(f #| ) |# x)^ y" (sexp-test/scene:shown #\^)))

(test "symbols hold Racket's punctuation, so the symbol at point is a whole name"
  (let ([b (buffers:make (buffers:free-name "s.rkt") "(string-append* a/b? x->y!)")])
    (modes:set-major-mode racket:mode b)
    (check-equal? '("string-append*" "a/b?" "x->y!")
                  (map (lambda (p) (call-with-values (lambda () (syntax:symbol-bounds b p))
                                     (lambda (s e) (syntax-test:between b s e))))
                       (list (syntax-test:after b "string-") (syntax-test:after b "a/") (syntax-test:after b "x-"))))))

(test "a character name ends at the first character that is no letter"
  (check-equal? '((atom "#\\tab") (atom "1")) (lexemes "#\\tab1")))

(test "M-; writes a ;; comment alone on its line"
  (check-equal? "(define x 1)\n;; |" (in-racket "(define x 1)\n|" "M-;")))

(test "a Racket buffer's step is 2 and its comment column 40"
  (let ([b (sexp-test/scene:show-in! racket:mode "|")])
    (check-equal? '(2 40) (buffers:with-buffer b (list (indentation:step) (comment-syntax:column))))))

(test "racket-langserver serves Racket"
  (check-equal? (list lsp:racket-langserver) (tables:ref lsp:language-servers "racket" #f)))
