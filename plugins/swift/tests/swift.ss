#!tuna
(import (tuna) (test) (test-user) (swift) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables) (comment)
        (lsp) (indentation) (treesit-test) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer swift:mode) (document:from-datum text)))))

(test "swift:mode derives from prog:mode, with the lighter Swift, and edits the language swift"
  (check-equal? (list swift:mode prog:mode) (modes:ancestry swift:mode))
  (check-equal? '("Swift" "swift") (list (modes:lighter swift:mode) (languages:of swift:mode))))

(test "the mode is chosen for names ending .swift and .swiftinterface, and a #! line naming swift"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (list swift:mode swift:mode)
                  (map (lambda (name) (auto-mode:by-file-name b name)) '("/p/App.swift" "/p/A.swiftinterface"))))
  (check-equal? swift:mode (auto-mode:by-interpreter (buffers:make (buffers:free-name "s") "#!/usr/bin/env swift\n") "s")))

(test "the grammar is tree-sitter-swift at the commit of the tag 0.7.4-with-generated-files, not nvim-treesitter's, which has no parser.c"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "swift")])
    (check-equal? (list "swift" url "82bb3a533e0801fd2bbaa11dc49676e10bf41948")
                  (list (languages:grammar-name swift:swift) (languages:grammar-url swift:swift)
                        (languages:grammar-commit swift:swift)))))

(test "// and /* */ are comments; strings take escapes, run across lines between three quotes, and are raw after #"
  (check-equal? '((atom "a") (string "\"b\\\"c\"") (string "\"\"\"\nd \" e\n\"\"\"") (string "#\"f \"g\"\\\"#") (comment "// h")
                  (comment "/* i */"))
                (lexemes "a \"b\\\"c\" \"\"\"\nd \" e\n\"\"\" #\"f \"g\"\\\"# // h\n/* i */")))

(test "a level is 2 columns, as swift-format writes it"
  (let ([b (sexp-test/scene:show-in! swift:mode "|")])
    (check-equal? 2 (buffers:with-buffer b (indentation:step)))))

(test "M-; on an empty line writes a // comment"
  (sexp-test/scene:show-in! swift:mode "let a = 1\n|")
  (test-user:press! "M-;")
  (check-equal? "let a = 1\n// |" (sexp-test/scene:shown)))

(test "sourcekit-lsp serves Swift"
  (check-equal? (list swift:sourcekit-lsp) (tables:ref lsp:language-servers "swift" #f)))
