#!tuna
(import (tuna) (test) (test-user) (fish) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables) (comment)
        (lsp) (treesit-test) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer fish:mode) (document:from-datum text)))))

(test "fish:mode derives from prog:mode, with the lighter Fish, and edits the language fish"
  (check-equal? (list fish:mode prog:mode) (modes:ancestry fish:mode))
  (check-equal? '("Fish" "fish") (list (modes:lighter fish:mode) (languages:of fish:mode))))

(test "the mode is chosen for names ending .fish and a #! line naming fish"
  (check-equal? fish:mode (auto-mode:by-file-name (buffers:make (buffers:free-name "n") "") "/h/.config/fish/config.fish"))
  (check-equal? fish:mode (auto-mode:by-interpreter (buffers:make (buffers:free-name "s") "#!/usr/bin/env fish\n") "s")))

(test "the grammar is tree-sitter-fish at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "fish")])
    (check-equal? (list "fish" url revision)
                  (list (languages:grammar-name fish:fish) (languages:grammar-url fish:fish)
                        (languages:grammar-commit fish:fish)))))

(test "# starts a comment only where a word could start; both quotes take escapes and run across lines"
  (check-equal? '((atom "a#b") (string "'c\\'\nd'") (string "\"e\\\"\nf\"") (atom "$g") (open "(") (atom "h") (close ")") (comment "# i"))
                (lexemes "a#b 'c\\'\nd' \"e\\\"\nf\" $g (h) # i")))

(test "M-; on an empty line writes a # comment"
  (sexp-test/scene:show-in! fish:mode "set -x A 1\n|")
  (test-user:press! "M-;")
  (check-equal? "set -x A 1\n# |" (sexp-test/scene:shown)))

(test "fish-lsp serves fish"
  (check-equal? (list fish:fish-lsp) (tables:ref lsp:language-servers "fish" #f)))
