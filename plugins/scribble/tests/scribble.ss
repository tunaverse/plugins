#!tuna
(import (tuna) (test) (test-user) (scribble) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables)
        (comment) (sexp) (strict-balance) (options) (layout) (views) (lsp) (sexp-test scene))

;; @ is the scene's usual mark.
(define (keys-in marked keys)
  (sexp-test/scene:show-in! scribble:mode marked #\| #\~)
  (test-user:press! keys)
  (sexp-test/scene:shown))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer scribble:mode) (document:from-datum text)))))

(test "scribble:mode derives from prog:mode, with the lighter Scribble, and edits the language scribble"
  (check-equal? (list scribble:mode prog:mode) (modes:ancestry scribble:mode))
  (check-equal? '("Scribble" "scribble") (list (modes:lighter scribble:mode) (languages:of scribble:mode))))

(test "the mode is chosen for .scrbl files, and the language is named by scrbl"
  (check-equal? scribble:mode (auto-mode:by-file-name (buffers:make (buffers:free-name "n") "") "/p/x.scrbl"))
  (check-equal? "scribble" (languages:of-name "scrbl")))

(test "racket-langserver serves Scribble"
  (check-equal? (list lsp:racket-langserver) (tables:ref lsp:language-servers "scribble" #f)))

(test "a page's text is read after its #lang line, and a file of another language as code"
  (check-equal? '((atom "#lang") (atom "scribble/base") (atom "a") (atom "\"b"))
                (lexemes "#lang scribble/base\na \"b"))
  (check-equal? '((comment ";; c") (atom "#lang") (atom "scribble/doc") (atom "(d"))
                (lexemes ";; c\n#lang scribble/doc\n(d"))
  (check-equal? '((atom "#lang") (atom "racket/base") (open "(") (atom "define") (atom "a") (close ")"))
                (lexemes "#lang racket/base\n(define a)")))

(test "comments before the #lang line are read where only the first line is asked about"
  (let ([b (sexp-test/scene:show-in! scribble:mode ";; a\n;; b\n#lang scribble/base\n@f{c}|")])
    (check-equal? '(comment) (map syntax:lexeme-class (syntax:lexemes b 1 3)))))

(test "a list read alone lexes as it does in the page"
  (check-equal? '((open "(") (atom "a") (string "\"(\"") (close ")")) (lexemes "(a \"(\")"))
  (check-equal? '((open "{") (atom "(a") (prefix "@") (atom "b") (close "}")) (lexemes "{(a @b}")))

(test "the sexp commands move over a command's name with its @, then its arguments, then its body"
  (check-equal? "#lang scribble/base\n@f| [x]" (keys-in "#lang scribble/base\n|@f [x]" "C-M-f"))
  (check-equal? "#lang scribble/base\n@f[x]{a (b}| y" (keys-in "#lang scribble/base\n|@f[x]{a (b} y" "C-M-f C-M-f C-M-f")))

(define (strictly marked keys)
  (sexp-test/scene:show-in! scribble:mode marked #\^ #\~)
  (buffers:with-buffer (views:buffer (layout:selected-view)) (options:set-local! strict-balance:mode #t))
  (test-user:press! keys)
  (sexp-test/scene:shown #\^))

(test "strict-balance pairs the brackets of Scheme, and no space splits a command from its arguments or body"
  (check-equal? "#lang scribble/base\n@f[(^)]" (strictly "#lang scribble/base\n@f[^]" "("))
  (check-equal? "#lang scribble/base\n@f{^}" (strictly "#lang scribble/base\n@f^" "{"))
  (check-equal? "#lang scribble/base\n@f[x]{^}" (strictly "#lang scribble/base\n@f[x]^" "{"))
  (check-equal? "#lang scribble/base\n@'f[^]" (strictly "#lang scribble/base\n@'f^" "["))
  (check-equal? "#lang scribble/base\n@f[(a x [^])]" (strictly "#lang scribble/base\n@f[(a x^)]" "[")))

(test "M-; writes a @; comment"
  (check-equal? "#lang scribble/base\n@; |" (keys-in "#lang scribble/base\n|" "M-;")))

;; The lexemes a buffer keeps from before an edit, resumed from the
;; edited line, are those of the same text lexed afresh.
(define (buffer-lexemes b)
  (map (lambda (l) (list (syntax:lexeme-class l) (syntax:lexeme-start l) (syntax:lexeme-end l) (syntax:lexeme-depth l)))
       (syntax:lexemes b 0 (document:length (buffers:document b)))))

(define (read-buffer name text)
  (let ([b (buffers:make (buffers:free-name name) text)])
    (modes:set-major-mode scribble:mode b)
    (buffer-lexemes b)
    b))

(define (check-as-fresh b)
  (check-equal? (buffer-lexemes (read-buffer "f.scrbl" (document:text (buffers:document b)))) (buffer-lexemes b)))

(test "an edit above or on a #lang line that is not the first reads the page from its start"
  (let ([b (read-buffer "h.scrbl" ";; a\n;; b\n#lang scribble/base\nc (d)")])
    (buffers:replace! b 10 10 "x")
    (check-as-fresh b)
    ;; The name on the #lang line, scribble/base, after ";; a\n;; bx\n#lang ".
    (buffers:replace! b 18 31 "racket/base")
    (check-as-fresh b)
    (buffers:replace! b 12 13 "")
    (check-as-fresh b)
    (buffers:replace! b 12 12 "#")
    (check-as-fresh b)))

(test "#lang with nothing after it is a header without a name"
  (let ([b (read-buffer "n.scrbl" "#lang \n")])
    (check-equal? '((atom 1 6 0)) (buffer-lexemes b))
    (buffers:replace! b 7 7 "\n")
    (check-as-fresh b)))
