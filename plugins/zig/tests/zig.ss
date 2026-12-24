#!tuna
(import (tuna) (test) (test-user) (zig) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables) (comment)
        (lsp) (treesit-test) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer zig:mode) (document:from-datum text)))))

(test "zig:mode derives from prog:mode, with the lighter Zig, and edits the language zig"
  (check-equal? (list zig:mode prog:mode) (modes:ancestry zig:mode))
  (check-equal? '("Zig" "zig") (list (modes:lighter zig:mode) (languages:of zig:mode))))

(test "the mode is chosen for names ending .zig and .zon"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (list zig:mode zig:mode)
                  (map (lambda (name) (auto-mode:by-file-name b name)) '("/p/build.zig" "/p/build.zig.zon")))))

(test "the grammar is tree-sitter-zig at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "zig")])
    (check-equal? (list "zig" url revision)
                  (list (languages:grammar-name zig:zig) (languages:grammar-url zig:zig) (languages:grammar-commit zig:zig)))))

(test "// starts a comment; strings and character literals take escapes and end with their line"
  (check-equal? '((atom "a") (string "\"b\\\"//\"") (string "'\\''") (comment "/// c") (string "\"d") (atom "e"))
                (lexemes "a \"b\\\"//\" '\\'' /// c\n\"d\ne")))

(test "M-; on an empty line writes a // comment"
  (sexp-test/scene:show-in! zig:mode "const a = 1;\n|")
  (test-user:press! "M-;")
  (check-equal? "const a = 1;\n// |" (sexp-test/scene:shown)))

(test "zls serves Zig"
  (check-equal? (list lsp:zls) (tables:ref lsp:language-servers "zig" #f)))
