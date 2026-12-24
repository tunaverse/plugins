#!tuna
(import (tuna) (test) (test-user) (djot) (languages) (modes) (auto-mode) (syntax) (buffers) (document) (tables) (comment)
        (lsp) (text) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer djot:mode) (document:from-datum text)))))

(test "djot:mode derives from text:mode, with the lighter Djot, and edits the language djot"
  (check-equal? (list djot:mode text:mode) (modes:ancestry djot:mode))
  (check-equal? '("Djot" "djot") (list (modes:lighter djot:mode) (languages:of djot:mode))))

(test "the mode is chosen for names ending .dj and .djot"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (list djot:mode djot:mode)
                  (map (lambda (name) (auto-mode:by-file-name b name)) '("/p/a.dj" "/p/notes.djot")))))

(test "{% %} is a comment; quotes and apostrophes in prose open nothing"
  (check-equal? '((atom "It's") (atom "\"a") (open "[") (atom "b") (close "]") (open "(") (atom "c") (close ")") (comment "{% d %}"))
                (lexemes "It's \"a [b](c) {% d %}")))

(test "M-; on an empty line writes a {% %} comment"
  (sexp-test/scene:show-in! djot:mode "Text.\n\n|")
  (test-user:press! "M-;")
  (check-equal? "Text.\n\n{% | %}" (sexp-test/scene:shown)))

(test "no language server is named for Djot"
  (check-equal? #f (tables:ref lsp:language-servers "djot" #f)))
