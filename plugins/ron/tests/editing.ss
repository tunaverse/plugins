#!tuna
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

(test "with strict-balance, an apostrophe or opening bracket typed at a later word of a line value is text, as the value reads it"
  (check-equal? "title Ada '|" (after "title Ada |" "'"))
  (check-equal? "note see [|" (after "note see |" "["))
  (check-equal? "m {\n  note see {|\n}" (after "m {\n  note see |\n}" "{")))

(test "with strict-balance, DEL and C-d in a line value holding an apostrophe or bracket delete one character"
  (check-equal? "title Ada 's wo|k" (after "title Ada 's wor|k" "DEL"))
  (check-equal? "note it's fi|e" (after "note it's fin|e" "DEL"))
  (check-equal? "note it's |ine" (after "note it's |fine" "C-d"))
  (check-equal? "note see [1 a|d" (after "note see [1 an|d" "DEL"))
  (check-equal? "note it|s" (after "note it'|s" "DEL"))
  (check-equal? "title Ada |" (after "title Ada [|" "DEL"))
  (check-equal? "m {\n  note see |1\n}" (after "m {\n  note see |[1\n}" "C-d")))

(test "with strict-balance, a closing bracket of another shape than the list holding the cursor is refused, naming the list's, and one outside every list is refused"
  (sexp-test/scene:show-in! ron:mode "m {\n  note see [|\n}")
  (check-equal? '((strict-balance:self-insert "the list here closes with }")) (editing-test/scene:press-reports! "]"))
  (check-equal? "m {\n  note see [|\n}" (sexp-test/scene:shown))
  (sexp-test/scene:show-in! ron:mode "note see [|")
  (check-equal? '((strict-balance:self-insert "not inside a list")) (editing-test/scene:press-reports! "]"))
  (check-equal? "note see [|" (sexp-test/scene:shown))
  (check-equal? "m {a [1]|}" (after "m {a [1|]}" "]"))
  (check-equal? "m {a 1}|" (after "m {a 1|}" "}")))

(test "with strict-balance, C-w refuses a region holding a map's opening brace whose partner is lines below"
  (sexp-test/scene:show-in! ron:mode "m @{|\n  a 1\n}\n")
  (check-equal? '((strict-balance:kill-region "the region is not balanced")) (editing-test/scene:press-reports! "C-w"))
  (check-equal? "m {|\n  a 1\n}\n" (sexp-test/scene:shown)))

(test "with strict-balance, an apostrophe typed in a fenced or multiline string is text"
  (check-equal? "note ''don'|t''" (after "note ''don|t''" "'"))
  (check-equal? "note '''\n  it'|s\n'''" (after "note '''\n  it|s\n'''" "'")))

(test "M-; after a value starts a ; comment at the comment column"
  (check-equal? (string-append "name Ada" (make-string 24 #\space) ";|") (after "name Ada|" "M-;")))

(test "C-M-f moves over a fenced string, a multiline string and a map"
  (check-equal? "a ''don't''|\n" (after "a |''don't''\n" "C-M-f"))
  (check-equal? "a '''\n  b [\n'''|\n" (after "a |'''\n  b [\n'''\n" "C-M-f"))
  (check-equal? "m {a 1 b [2]}|" (after "m |{a 1 b [2]}" "C-M-f")))
