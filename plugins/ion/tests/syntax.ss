#!tuna
(import (tuna) (test) (test-user) (ion) (comment) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables) (lsp)
        (sexp) (editing-test scene) (sexp-test scene))

(define (lexemes text)
  (let ([doc (document:from-datum text)])
    (map (lambda (l) (list (syntax:lexeme-class l) (document:text doc (syntax:lexeme-start l) (syntax:lexeme-end l))))
         (filter (lambda (l) (memq (syntax:lexeme-class l) '(string comment open close)))
                 (vector->list ((syntax:lexer ion:mode) doc))))))

(test "ion:mode derives from prog:mode, edits the language ion and opens files ending .ion; ion:server serves it"
  (check-equal? (list ion:mode prog:mode) (modes:ancestry ion:mode))
  (check-equal? '("Ion" "ion") (list (modes:lighter ion:mode) (languages:of ion:mode)))
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? ion:mode (auto-mode:by-file-name b "/p/square.ion")))
  (check-equal? (list ion:server) (tables:ref lsp:language-servers "ion" #f)))

(test "two semicolons start a comment anywhere, one separates statements"
  (check-equal? '((comment ";; c")) (lexemes "set x 1 ;; c"))
  (check-equal? '((comment ";;c")) (lexemes "set x a;b;;c"))
  (check-equal? '((open "[") (close "]") (comment ";;; y")) (lexemes "x [1];;; y")))

(test "a quote starts a string only where a word could, a single-quoted string takes no escape, and both run across lines"
  (check-equal? '() (lexemes "x a'b'c a\"b\"c $x'a' #'a' <'a'> a:'b'"))
  (check-equal? '((open "(") (string "'a'") (close ")") (string "'b'") (string "'c'")) (lexemes "('a') 'b''c'"))
  (check-equal? '((string "'it\\'")) (lexemes "x 'it\\'s"))
  (check-equal? '((string "\"a \\\" ;; b\"")) (lexemes "x \"a \\\" ;; b\""))
  (check-equal? '((string "'a\n b'") (comment ";; c")) (lexemes "x 'a\n b' ;; c")))

(test "a triple-quoted string holds quotes, brackets and ;; and runs across lines, and an empty one is whole"
  (check-equal? '((string "'''a 'b' ( [ ;; c'''")) (lexemes "x '''a 'b' ( [ ;; c'''"))
  (check-equal? '((string "'''\n  multi ;; line\n  '''") (comment ";; after")) (lexemes "x '''\n  multi ;; line\n  ''' ;; after"))
  (check-equal? '((string "''") (comment ";; z") (string "''''''")) (lexemes "x '' ;; z\ny ''''''")))

(test "M-; on an empty line writes a ;; comment"
  (sexp-test/scene:show-in! ion:mode "set x 1\n|")
  (test-user:press! "M-;")
  (check-equal? "set x 1\n;; |" (sexp-test/scene:shown)))

(test "a bracket inserted as a pair after # opens Ion's #( or #{ with no space between; after a word it gains one"
  (sexp-test/scene:show-in! ion:mode "set f #|")
  (test-user:press! "M-(")
  (check-equal? "set f #(|)" (sexp-test/scene:shown))
  (sexp-test/scene:show-in! ion:mode "set m #|")
  (sexp:insert-pair (editing-test/scene:view) 0 "{" "}")
  (check-equal? "set m #{|}" (sexp-test/scene:shown))
  (sexp-test/scene:show-in! ion:mode "set m x|")
  (test-user:press! "M-(")
  (check-equal? "set m x (|)" (sexp-test/scene:shown)))
