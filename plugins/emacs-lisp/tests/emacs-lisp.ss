#!tuna
(import (tuna) (test) (test-user) (emacs-lisp) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables)
        (comment) (sexp) (lsp) (syntax-test) (sexp-test scene))

(define (in-elisp marked keys)
  (sexp-test/scene:show-in! emacs-lisp:mode marked)
  (test-user:press! keys)
  (sexp-test/scene:shown))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer emacs-lisp:mode) (document:from-datum text)))))

(test "emacs-lisp:mode derives from prog:mode, with the lighter ELisp, and edits the language emacs-lisp"
  (check-equal? (list emacs-lisp:mode prog:mode) (modes:ancestry emacs-lisp:mode))
  (check-equal? '("ELisp" "emacs-lisp") (list (modes:lighter emacs-lisp:mode) (languages:of emacs-lisp:mode))))

(test "the mode is chosen for .el files, the names Emacs gives it, .dir-locals.el and a #! line naming emacs"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (make-list 7 emacs-lisp:mode)
                  (map (lambda (name) (auto-mode:by-file-name b name))
                       '("/p/init.el" "/h/.emacs" "/h/.gnus" "/h/.viper" "/h/_emacs" "/p/Project.ede" "/p/.dir-locals.el"))))
  (check-equal? emacs-lisp:mode
                (auto-mode:by-interpreter (buffers:make (buffers:free-name "s") "#!/usr/bin/env -S emacs --script\n") "s")))

(test "the grammar is tree-sitter-elisp"
  (check-equal? (list "elisp" "https://github.com/Wilfred/tree-sitter-elisp" "0cbf0906d9ee707c8c109422fba9cdd17ae13dcf")
                (list (languages:grammar-name emacs-lisp:elisp) (languages:grammar-url emacs-lisp:elisp)
                      (languages:grammar-commit emacs-lisp:elisp))))

(test "a character literal takes its modifiers and escapes, so a bracket or quote in one is no bracket or quote"
  (check-equal? '((atom "?\\(") (atom "?(") (atom "?a") (atom "?\\C-\\M-x") (atom "?\\^I") (atom "?\\x41") (atom "?\\101")
                  (atom "?\\N{SPACE}") (atom "?\"") (atom "?;") (atom "foo?") (atom "?\\s-a"))
                (lexemes "?\\( ?( ?a ?\\C-\\M-x ?\\^I ?\\x41 ?\\101 ?\\N{SPACE} ?\" ?; foo? ?\\s-a")))

(test "strings escape, ; comments, #' and backquote are prefixes, and #s( #( #[ open lists"
  (check-equal? '((string "\"a\\\"b\nc\"") (comment "; (d") (prefix "#'") (atom "f") (prefix "`") (open "(") (prefix ",@")
                  (atom "x") (close ")") (open "#s(") (close ")") (open "#(") (close ")") (open "#[") (close "]"))
                (lexemes "\"a\\\"b\nc\" ; (d\n#'f `(,@x) #s() #() #[]")))

(test "a symbol keeps an escaped delimiter, and #& writes a bool vector before its string"
  (check-equal? '((atom "a\\ b\\(") (prefix "#&8") (string "\"x\"") (atom "#:s") (atom "##") (prefix "#1=") (atom "#1#"))
                (lexemes "a\\ b\\( #&8\"x\" #:s ## #1= #1#")))

(test "brackets of different shapes are mismatched, and a string left open is open-ended"
  (let ([v ((syntax:lexer emacs-lisp:mode) (document:from-datum "[) \"a"))])
    (check-equal? '(#f #t #f) (map syntax:lexeme-mismatched? (vector->list v)))
    (check-equal? '(#f #f #t) (map syntax:lexeme-open-ended? (vector->list v)))))

(test "the sexp commands move over a form with brackets in its strings and characters"
  (check-equal? "(f ?\\( \")\" [?\\]])| y" (in-elisp "|(f ?\\( \")\" [?\\]]) y" "C-M-f")))

(test "symbols hold Emacs Lisp's punctuation, so the symbol at point is a whole name"
  (let ([b (buffers:make (buffers:free-name "s.el") "(my/foo-bar<= x{y})")])
    (modes:set-major-mode emacs-lisp:mode b)
    (check-equal? '("my/foo-bar<=" "x{y}")
                  (map (lambda (p) (call-with-values (lambda () (syntax:symbol-bounds b p))
                                     (lambda (s e) (syntax-test:between b s e))))
                       (list (syntax-test:after b "my/") (syntax-test:after b "x"))))))

(test "M-; writes a ;; comment alone on its line"
  (check-equal? "(setq x 1)\n;; |" (in-elisp "(setq x 1)\n|" "M-;")))

(test "no language server is named for Emacs Lisp"
  (check-equal? #f (tables:ref lsp:language-servers "emacs-lisp" #f)))
