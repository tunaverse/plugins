#!tuna
(import (tuna) (test) (test-user) (d2) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables) (comment)
        (lsp) (indentation) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer d2:mode) (document:from-datum text)))))

(test "d2:mode derives from prog:mode, with the lighter D2, and edits the language d2"
  (check-equal? (list d2:mode prog:mode) (modes:ancestry d2:mode))
  (check-equal? '("D2" "d2") (list (modes:lighter d2:mode) (languages:of d2:mode))))

(test "the mode is chosen for names ending .d2"
  (check-equal? d2:mode (auto-mode:by-file-name (buffers:make (buffers:free-name "n") "") "/p/system.d2")))

(test "# and three quotes are comments; a quote inside a word opens no string"
  (check-equal? '((atom "a:") (atom "it's") (comment "# b") (comment "\"\"\"\nc\n\"\"\"") (atom "d:") (string "\"# e\"")
                  (atom "f:") (string "'g'"))
                (lexemes "a: it's # b\n\"\"\"\nc\n\"\"\"\nd: \"# e\" f: 'g'")))

(test "a block string's text holds no comment, quote or bracket"
  (check-equal? '((atom "a:") (string "|md\n  # It's (b\n|") (atom "c:") (string "||go\n  d | e\n||") (atom "f:")
                  (string "|`ts\n  g || h\n`|"))
                (lexemes "a: |md\n  # It's (b\n|\nc: ||go\n  d | e\n||\nf: |`ts\n  g || h\n`|")))

(test "a | inside a word, as in read|write, opens no string, and one after a : does"
  (check-equal? '((atom "x:") (atom "read|write") (atom "y:") (open "{") (atom "z") (close "}"))
                (lexemes "x: read|write\ny: {z}"))
  (check-equal? '((atom "a||b") (atom "c")) (lexemes "a||b c"))
  (check-equal? '((atom "x:") (string "|md a|")) (lexemes "x:|md a|")))

(test "a level is 2 columns, as d2 fmt writes it"
  (let ([b (sexp-test/scene:show-in! d2:mode "|")])
    (check-equal? 2 (buffers:with-buffer b (indentation:step)))))

(test "M-; on an empty line writes a # comment"
  (sexp-test/scene:show-in! d2:mode "a -> b\n|")
  (test-user:press! "M-;")
  (check-equal? "a -> b\n# |" (sexp-test/scene:shown)))

(test "no language server is named for D2"
  (check-equal? #f (tables:ref lsp:language-servers "d2" #f)))
