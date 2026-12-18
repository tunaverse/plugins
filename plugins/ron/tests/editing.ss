(import (tuna) (test) (test-user) (options) (ron) (strict-balance) (sexp) (comment) (editing-test scene) (sexp-test scene))

(define (after marked keys)
  (sexp-test/scene:show-in! ron:mode marked)
  (test-user:press! keys)
  (sexp-test/scene:shown))

(options:set! strict-balance:mode #t)

(test "with strict-balance, an apostrophe, a semicolon or a parenthesis typed inside a word is part of it"
  (check-equal? "title Bagwell'|s ideas" (after "title Bagwell|s ideas" "'"))
  (check-equal? "name a;|b" (after "name a|b" ";"))
  (check-equal? "label hello (|" (after "label hello |" "(")))

(test "with strict-balance, an apostrophe at a value's start types a string's pair, and an opening bracket a list's"
  (check-equal? "name '|'" (after "name |" "'"))
  (check-equal? "items [|]" (after "items |" "["))
  (check-equal? "m {|}" (after "m |" "{")))

(test "with strict-balance, an apostrophe typed in a fenced or multiline string is text"
  (check-equal? "note ''don'|t''" (after "note ''don|t''" "'"))
  (check-equal? "note '''\n  it'|s\n'''" (after "note '''\n  it|s\n'''" "'")))

(test "M-; after a value starts a ; comment at the comment column"
  (check-equal? (string-append "name Ada" (make-string 24 #\space) ";|") (after "name Ada|" "M-;")))

(test "C-M-f moves over a fenced string, a multiline string and a map"
  (check-equal? "a ''don't''|\n" (after "a |''don't''\n" "C-M-f"))
  (check-equal? "a '''\n  b [\n'''|\n" (after "a |'''\n  b [\n'''\n" "C-M-f"))
  (check-equal? "m {a 1 b [2]}|" (after "m |{a 1 b [2]}" "C-M-f")))
