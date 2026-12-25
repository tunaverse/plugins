#!tuna
(import (tuna) (test) (test-user) (views) (sexp) (editing-test scene) (sexp-test scene))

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
