#!tuna
(import (tuna) (test) (test-user) (views) (sql) (racket) (emacs-lisp) (javascript) (chez-scheme) (sexp)
        (editing-test scene) (sexp-test scene))

(define (after-command marked command . args)
  (sexp-test/scene:show! marked)
  (apply editing-test/scene:run command args)
  (sexp-test/scene:shown))

(define (raised marked command . args)
  (sexp-test/scene:show! marked)
  (editing-test/scene:reports-during (lambda () (apply editing-test/scene:run command args))))

(test "slurp-forward takes the sexps after the list holding the cursor into it"
  (check-equal? "(a (b |c d) e)" (after-command "(a (b |c) d e)" sexp:slurp-forward 1))
  (check-equal? "(a (b |c d e))" (after-command "(a (b |c) d e)" sexp:slurp-forward 2))
  (check-equal? '((sexp:slurp-forward "no next sexp")) (raised "(a (b |c))" sexp:slurp-forward 1)))

(test "barf-forward gives up the list's last sexps"
  (check-equal? "(a (b |c) d)" (after-command "(a (b |c d))" sexp:barf-forward 1))
  (check-equal? "(a (b) |c)" (after-command "(a (b |c))" sexp:barf-forward 1))
  (check-equal? '((sexp:barf-forward "no sexp to give up")) (raised "(a (|))" sexp:barf-forward 1)))

(test "slurp-backward takes the sexps before the list into it"
  (check-equal? "(a (b c |d))" (after-command "(a b (c |d))" sexp:slurp-backward 1)))

(test "barf-backward gives up the list's first sexps"
  (check-equal? "(a b (c |d))" (after-command "(a (b c |d))" sexp:barf-backward 1)))

(test "splice deletes the brackets of the list holding the cursor, or the quotes of a string"
  (check-equal? "(a b |c d e)" (after-command "(a (b |c d) e)" sexp:splice))
  (check-equal? "(a b |c d)" (after-command "(a \"b |c\" d)" sexp:splice)))

(test "split makes the list or string holding the cursor two"
  (check-equal? "(a b)| (c)" (after-command "(a b| c)" sexp:split))
  (check-equal? "(\"a b\"| \" c\")" (after-command "(\"a b| c\")" sexp:split)))

(test "join makes two lists, or two strings, beside the cursor one"
  (check-equal? "(a b| c d)" (after-command "(a b)| (c d)" sexp:join))
  (check-equal? "\"a |b\"" (after-command "\"a \"| \"b\"" sexp:join)))

(test "the structure edits raise in a comment, and slurping, barfing and joining in a string"
  (check-equal? '((sexp:slurp-forward "in a string")) (raised "(a \"b |c\" d)" sexp:slurp-forward 1))
  (check-equal? '((sexp:join "in a comment")) (raised "(a ; b| c\n d)" sexp:join))
  (check-equal? '((sexp:splice "in a comment")) (raised "(a ; b| c\n d)" sexp:splice)))

(define (check-refused command message marked)
  (check-equal? (list (list command message)) (raised marked (if (eq? command 'sexp:join) sexp:join sexp:split)))
  (check-equal? marked (sexp-test/scene:shown)))

(test "join refuses lists of different kinds"
  (for-each
    (lambda (marked) (check-refused 'sexp:join "the lists are of different kinds" marked))
    '("()| []" "(a) |[b]" "[a] |(b)" "(a)| #(b)"))
  (check-equal? "#(a| b)" (after-command "#(a)| (b)" sexp:join)))

(test "join puts a space between lists that touch, so their atoms stay two"
  (check-equal? "(a| b)" (after-command "(a)|(b)" sexp:join)))

(test "barf-forward puts the closing bracket after a line comment, not in it"
  (check-equal? "(a ; c\n )\n|b" (after-command "(a ; c\n |b)" sexp:barf-forward 1))
  (check-equal? "(a ;\n )\n|b" (after-command "(a ;\n |b)" sexp:barf-forward 1))
  (sexp-test/scene:show! "(a #| c |# ‸b)" #\‸ #\¦)
  (editing-test/scene:run sexp:barf-forward 1)
  (check-equal? "(a #| c |#) ‸b" (sexp-test/scene:shown #\‸))
  (check-equal? "(a #;c) |b" (after-command "(a #;c |b)" sexp:barf-forward 1)))

(test "split after a line comment closes the list on the line after it"
  (check-equal? "(a ; c\n )| (b)" (after-command "(a ; c\n| b)" sexp:split)))

(test "split closes before it opens where no blank is at the cursor"
  (check-equal? "(a)| (b)" (after-command "(a|b)" sexp:split))
  (check-equal? "(a)| ((b))" (after-command "(a|(b))" sexp:split)))

(test "split after an escape in a string goes past the escaped character"
  (check-equal? "(\"a\\b\"| \"\")" (after-command "(\"a\\|b\")" sexp:split)))

(test "barf-forward and split leave the space of #\\ in its literal"
  (check-equal? "(a #\\ ) |b" (after-command "(a #\\  |b)" sexp:barf-forward 1))
  (check-equal? "(a #\\ )| (b)" (after-command "(a #\\ | b)" sexp:split)))

(test "split raises inside a character literal"
  (for-each
    (lambda (marked) (check-refused 'sexp:split "in a character literal" marked))
    '("(a #|\\( b)" "(a #\\|( b)")))

(test "raise from inside a character literal raises the whole literal"
  (check-equal? "(|#\\) x)" (after-command "((#|\\)) x)" sexp:raise 1))
  (check-equal? "(a |#\\()" (after-command "(a (#\\|( b))" sexp:raise 1)))

(test "raise refuses a region that would leave a bracket without its partner"
  (check-equal? '((sexp:raise "the region is not balanced")) (raised "(x |y) (a b@)" sexp:raise 1))
  (check-equal? "(x |y) (a b)" (sexp-test/scene:shown))
  (check-equal? '((sexp:raise "the region is not balanced")) (raised "((x |a ; c@\n) y)" sexp:raise 1))
  (check-equal? "((x |a ; c\n) y)" (sexp-test/scene:shown)))

(test "raise refuses a region that ends inside a string, though its text balances alone"
  (check-equal? '((sexp:raise "the region is not balanced")) (raised "(\"@a\\\"b\"|)" sexp:raise 1))
  (check-equal? "(\"a\\\"b\"|)" (sexp-test/scene:shown)))

(test "barf-backward puts a space before a vector's #( where it would join what it passed"
  (check-equal? "|1 #()" (after-command "#(|1)" sexp:barf-backward 1)))

(test "splice, delete-pair and split take the quote of a string that opens with more, such as Racket's #rx\"a\""
  (define (after marked command)
    (sexp-test/scene:show-in! racket:mode marked)
    (let ([reports (editing-test/scene:reports-during (lambda () (editing-test/scene:run command)))])
      (list reports (sexp-test/scene:shown))))
  (check-equal? '(() "#rxa|b") (after "#rx\"a|b\"" sexp:splice))
  (check-equal? '(() "|#rxab") (after "|#rx\"ab\"" sexp:delete-pair))
  (check-equal? '(() "#rx\"a\"| \"b\"") (after "#rx\"a|b\"" sexp:split))
  (check-equal? '(((sexp:split "in a string")) "#r|x\"ab\"") (after "#r|x\"ab\"" sexp:split)))

;; Known: splice, split and join take a string's delimiter for one
;; character, so half of each $$ stays, and what is split off an E string
;; has no E, without which its backslash escapes nothing.
(test "splice and split in a string that opens with no quote act on its delimiters, not on a quote in its text"
  (sexp-test/scene:show-in! sql:mode "$$ a 'b' |c $$")
  (editing-test/scene:run sexp:splice)
  (check-equal? "$ a 'b' |c $" (sexp-test/scene:shown))
  (sexp-test/scene:show-in! sql:mode "$$ a|b $$")
  (editing-test/scene:run sexp:split)
  (check-equal? "$$ a$| $b $$" (sexp-test/scene:shown))
  (sexp-test/scene:show-in! sql:mode "E'a|b\\n'")
  (editing-test/scene:run sexp:split)
  (check-equal? "E'a'| 'b\\n'" (sexp-test/scene:shown)))

;; Known: the lines a command changes are indented by a mode without an
;; indenter of its own even inside a string, so the string's text changes.
(test "slurp-forward over a string of several lines in SQL indents the string's lines"
  (sexp-test/scene:show-in! sql:mode "(|a) 'b\n  c'")
  (editing-test/scene:run sexp:slurp-forward 1)
  (check-equal? "(|a 'b\nc')" (sexp-test/scene:shown)))

;; Known: Emacs Lisp's ?( has no backslash, so a cursor between ? and ( is
;; not taken to be in a character literal, and a kill there takes the (.
(test "C-M-k between the ? and the ( of Emacs Lisp's ?( kills the ( alone"
  (sexp-test/scene:show-in! emacs-lisp:mode "?|( a")
  (test-user:press! "C-M-k")
  (check-equal? "?| a" (sexp-test/scene:shown)))

(test "M-( refuses a region whose ends are in two strings, though its text balances alone"
  (sexp-test/scene:show! "\"a\\\"|b\" \"c\\\"@d\"")
  (check-equal? '((sexp:insert-pair "the region is not balanced")) (editing-test/scene:press-reports! "M-("))
  (check-equal? "\"a\\\"|b\" \"c\\\"d\"" (sexp-test/scene:shown)))

;; Known: JavaScript's mode names no escape, so split does not step past
;; the quote a backslash escapes, and the space lands inside the string.
(test "split after a backslash in a JavaScript string puts the quotes before the escaped one"
  (sexp-test/scene:show-in! javascript:mode "'\\|''")
  (editing-test/scene:run sexp:split)
  (check-equal? "'\\'| '''" (sexp-test/scene:shown)))

;; Known: a |bar| symbol is one atom that split cuts like any other, so
;; the brackets go inside it and the list stays whole.
(test "split inside a |bar| symbol writes the brackets into the symbol"
  (sexp-test/scene:show-in! chez-scheme:mode "(|a‸b|)" #\‸ #\¦)
  (editing-test/scene:run sexp:split)
  (check-equal? "(|a)‸ (b|)" (sexp-test/scene:shown #\‸)))

;; Known: a symbol's \x41; escape is cut as any atom's text, and the ; left
;; of it starts a comment.
(test "C-M-DEL from inside a symbol's escape leaves its end, which reads as a comment"
  (sexp-test/scene:show-in! chez-scheme:mode "(x\\x4‸1;\n)" #\‸ #\¦)
  (test-user:press! "C-M-DEL")
  (check-equal? "(‸1;\n)" (sexp-test/scene:shown #\‸)))
