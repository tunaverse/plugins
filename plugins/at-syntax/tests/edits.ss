#!tuna
(import (tuna) (test) (tables) (buffers) (document) (modes) (syntax) (scribble) (dingo) (syntax-test edits))

;; The lexer reads a text with no header as a list read alone, and a
;; buffer's as a page.
(define (read-as-page b doc)
  (let-values ([(lexemes stop states)
                ((tables:ref syntax:resumers (syntax:lexer (modes:major-mode b)) #f) doc 0 #f (document:length doc))])
    lexemes))

(define (page-in mode)
  (lambda (text)
    (let ([b (buffers:make (buffers:free-name "page") text)])
      (modes:set-major-mode mode b)
      b)))

(define fragments
  '("@f[\"a\nb\" c]{d\n" "@;{e\n}\n" "@g|{h\n|@i{j}}|\n}\n" "@(k\n #| l\n |# m)\n" "@\"n\no\"\n" "@|(p q)| r\n"))

(define pieces '("x" "@" "{" "}" "[" "]" "(" ")" "|" "\"" ";" "@;" "#|" "|#" "#" "\\" "'" "\n" " " "|{" "}|"))

(test "after any edits, a Scribble page's lexemes are those of the page read from its start"
  (syntax-test/edits:check-lexemes (append '("#lang scribble/base\n" "#lang racket/base\n" ";; a\n") fragments)
    (append pieces '("#lang " "#lang scribble\n" ";; ")) (page-in scribble:mode) read-as-page))

(test "after any edits, a Dingo page's lexemes are those of the page read from its start"
  (tables:set! dingo:languages "test/lozenge" #\◊)
  (syntax-test/edits:check-lexemes (append '("#!dingo\n" "#!test/lozenge\n" "◊f[x]{y\n}\n") fragments)
    (append pieces '("#!dingo" "◊")) (page-in dingo:mode) read-as-page))
