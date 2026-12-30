#!tuna
(import (tuna) (test) (test-user) (dingo) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables)
        (views) (layout) (comment) (comment-syntax) (sexp) (strict-balance) (options) (sexp-test scene))

(tables:set! dingo:languages "test-page" #\x25CA)

(define (keys-in marked keys)
  (sexp-test/scene:show-in! dingo:mode marked #\| #\~)
  (test-user:press! keys)
  (sexp-test/scene:shown))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer dingo:mode) (document:from-datum text)))))

(test "dingo:mode derives from prog:mode, with the lighter Dingo, and edits the language dingo"
  (check-equal? (list dingo:mode prog:mode) (modes:ancestry dingo:mode))
  (check-equal? '("Dingo" "dingo") (list (modes:lighter dingo:mode) (languages:of dingo:mode))))

(test "the mode is chosen for .dm files and a first line starting #!dingo"
  (check-equal? dingo:mode (auto-mode:by-file-name (buffers:make (buffers:free-name "n") "") "/p/x.dm"))
  (check-equal? dingo:mode (auto-mode:choose (buffers:make (buffers:free-name "n") "#!dingo test-page\nx\n") "/p/x.ss"))
  (check-equal? dingo:mode (auto-mode:choose (buffers:make (buffers:free-name "n") "#!dingo\n") "/p/x.txt"))
  (check (not (eq? dingo:mode (auto-mode:choose (buffers:make (buffers:free-name "n") "#!dingo/plugin\n") "/p/x.txt")))))

(test "a first line is a directive, followed by page text, and the name on it sets the command character"
  (check-equal? '((atom "#!dingo") (prefix "@") (atom "a")) (lexemes "#!dingo\n@a"))
  (check-equal? '((atom "#!dingo test-page") (atom "@a") (prefix "◊") (atom "b")) (lexemes "#!dingo test-page\n@a ◊b"))
  (check-equal? '((atom "#!dingo other") (prefix "@") (atom "a")) (lexemes "#!dingo other\n@a")))

(test "the Scheme inside is Chez's: its strings, characters, block comments and [ ]"
  (check-equal? '((atom "#!dingo") (prefix "@") (atom "f") (open "[") (atom "#\\]") (string "\"]\"") (comment "#| ] |#")
                  (open "[") (atom "#:x") (close "]") (atom "a") (close "]"))
                (lexemes "#!dingo\n@f[#\\] \"]\" #| ] |# [#:x] a]")))

(test "a command's name ends where Chez's symbol does"
  (check-equal? '((atom "#!dingo") (prefix "@") (atom "a") (atom "#t")) (lexemes "#!dingo\n@a#t")))

(test "a page without a #! line reads with @ commands in plain text"
  (let ([b (buffers:make (buffers:free-name "plain.dm") "x@a")])
    (modes:set-major-mode dingo:mode b)
    (check-equal? '(atom prefix atom) (map syntax:lexeme-class (syntax:lexemes b 0 (document:length (buffers:document b)))))))

(test "the sexp commands move over a command and its body"
  (check-equal? "#!dingo test-page\n◊f{a}| b" (keys-in "#!dingo test-page\n|◊f{a} b" "C-M-f C-M-f")))

(test "strict-balance puts no space between a command of the page's character and its body"
  (sexp-test/scene:show-in! dingo:mode "#!dingo test-page\n◊f^" #\^ #\~)
  (buffers:with-buffer (views:buffer (layout:selected-view)) (options:set-local! strict-balance:mode #t))
  (test-user:press! "{")
  (check-equal? "#!dingo test-page\n◊f{^}" (sexp-test/scene:shown #\^)))

(test "M-; writes a comment with the page's command character, which follows its first line"
  (check-equal? "#!dingo test-page\n◊; |" (keys-in "#!dingo test-page\n|" "M-;"))
  (check-equal? "#!dingo\n@; |" (keys-in "#!dingo\n|" "M-;"))
  (let ([b (sexp-test/scene:show-in! dingo:mode "#!dingo\nx|")])
    (buffers:replace! b 8 8 " test-page")
    (check-equal? "◊;" (let-values ([(start end) (comment-syntax:delimiters b)]) start))))
