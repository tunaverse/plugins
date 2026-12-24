#!tuna
(import (tuna) (test) (test-user) (options) (buffers) (document) (views) (dust) (strict-balance) (sexp) (comment)
        (show-paren) (editing-test scene) (sexp-test scene))

(define (show! marked) (sexp-test/scene:show-in! dust:mode marked))

(define (after marked keys)
  (show! marked)
  (test-user:press! keys)
  (sexp-test/scene:shown))

(options:set! strict-balance:mode #t)

(test "with strict-balance, an apostrophe or semicolon typed inside a word is part of it"
  (check-equal? "[don'|t]" (after "[don|t]" "'"))
  (check-equal? "[a;|b]" (after "[a|b]" ";")))

(test "with strict-balance, an apostrophe at a token's start types a string's pair, and an opening bracket a list's"
  (check-equal? "(f '|')" (after "(f |)" "'"))
  (check-equal? "(f (|))" (after "(f |)" "("))
  (check-equal? "(f [|])" (after "(f |)" "["))
  (check-equal? "(f {|})" (after "(f |)" "{")))

(test "with strict-balance, typing a key in an empty map keeps its closing brace"
  (check-equal? "{a|}" (after "{|}" "a"))
  (check-equal? "{a 1|}" (after "{a|}" "SPC 1")))

(test "with strict-balance, a bracket in a string goes in alone, and a comment start before a closing bracket moves the bracket to the next line"
  (check-equal? "'a (|b'" (after "'a |b'" "("))
  (check-equal? "[a ;|b\n]" (after "[a |b]" ";")))

(test "with strict-balance, an apostrophe typed in a fenced or multiline string is text, and in a quoted string is refused"
  (check-equal? "''don'|t''" (after "''don|t''" "'"))
  (check-equal? "(f '''\n  don'|t\n  ''')" (after "(f '''\n  don|t\n  ''')" "'"))
  (show! "('a |b')")
  (check-equal? '((strict-balance:self-insert "the mode's strings have no escape")) (editing-test/scene:press-reports! "'"))
  (check-equal? "('a |b')" (sexp-test/scene:shown)))

(test "with strict-balance, a bracket typed on a later line of a template that spans lines goes in alone"
  (check-equal? "(f ~'a ,x\nb (|')" (after "(f ~'a ,x\nb |')" "("))
  (check-equal? "(f ~'a ,x\nb [|')" (after "(f ~'a ,x\nb |')" "[")))

(test "with strict-balance, DEL in a word holding an apostrophe deletes one character"
  (check-equal? "[don|t]" (after "[don'|t]" "DEL"))
  (check-equal? "[do|'t]" (after "[don|'t]" "DEL")))

(test "with strict-balance, a closing bracket of another shape than the list holding the cursor is refused, also where the list has no closer"
  (show! "(f [a |b])")
  (check-equal? '((strict-balance:self-insert "the list here closes with ]")) (editing-test/scene:press-reports! ")"))
  (check-equal? "(f [a |b])" (sexp-test/scene:shown))
  (show! "(f |")
  (check-equal? '((strict-balance:self-insert "the list here closes with )")) (editing-test/scene:press-reports! "]"))
  (check-equal? "(f |" (sexp-test/scene:shown))
  (check-equal? "(f [a b]|)" (after "(f [a |b])" "]")))

(test "with strict-balance, a mute prefix types alone"
  (check-equal? "(do \\|(f x))" (after "(do |(f x))" "\\")))

(test "M-; after code starts a ; comment at the comment column, and on an empty line a ; comment"
  (check-equal? (string-append "(def x 1)" (make-string 23 #\space) ";|") (after "(def x 1)|" "M-;"))
  (check-equal? "(def x 1)\n; |" (after "(def x 1)\n|" "M-;")))

(test "C-M-f and C-M-b move over a string, a fenced string, a multiline string and a map"
  (check-equal? "'a b'| {a 1}" (after "|'a b' {a 1}" "C-M-f"))
  (check-equal? "'a b' {a 1}|" (after "'a b' |{a 1}" "C-M-f"))
  (check-equal? "''don't''| x" (after "|''don't'' x" "C-M-f"))
  (check-equal? "(f '''\n  a (\n  ''')| x" (after "(f |'''\n  a (\n  ''') x" "C-M-u C-M-f"))
  (check-equal? "|(f ~'a ,(g) b')" (after "(f ~'a ,(g) b')|" "C-M-b")))

(test "show-paren matches brackets the lexer finds, not those in strings and comments"
  (let ([b (show! "(f '(' ; )\n x)|")])
    (test-user:settle)
    (check-equal? '(("(" show-paren.match) (")" show-paren.match))
                  (let ([doc (buffers:document b)])
                    (map (lambda (s) (list (buffers:text-between doc (car s) (cadr s)) (cdr (assq 'face (caddr s)))))
                         (buffers:spans (buffers:layer b show-paren:highlights (editing-test/scene:view)) 0 (document:length doc)))))
    (check-equal? '((1 2) (14 15))
                  (map (lambda (s) (list (car s) (cadr s)))
                       (buffers:spans (buffers:layer b show-paren:highlights (editing-test/scene:view)) 0 (document:length (buffers:document b)))))))
