#!tuna
(import (tuna) (test) (test-user) (ion) (indentation) (editing) (electric-pair) (strict-balance) (options) (modes)
        (buffers) (document) (sexp-test scene))

(define (joined lines)
  (fold-left (lambda (text line) (string-append text "\n" line)) (car lines) (cdr lines)))

;; The lines after indenting every line of a buffer holding them.
(define (indented . lines)
  (let ([b (buffers:make (buffers:free-name "i.ion") (joined lines))])
    (modes:set-major-mode ion:mode b)
    (indentation:lines! b)
    (document:text (buffers:document b))))

(define (check-indented . lines)
  (check-equal? (joined lines) (apply indented lines)))

(define (check-stripped . lines)
  (define (strip line)
    (let loop ([i 0]) (if (and (< i (string-length line)) (char=? #\space (string-ref line i))) (loop (+ i 1)) (substring line i (string-length line)))))
  (check-equal? (joined lines) (apply indented (map strip lines))))

(define (after marked keys)
  (sexp-test/scene:show-in! ion:mode marked)
  (test-user:press! keys)
  (sexp-test/scene:shown))

(test "a block's lines go one step in and its closing brace to the statement's column, a step being 2 whatever the setting"
  (options:set! indentation:step 8)
  (check-stripped
    "set f #(x) {"
    "  if (= $x 1) {"
    "    print one"
    "  } else {"
    "    print two"
    "  }"
    "}"
    "f 1")
  (options:set! indentation:step 4))

(test "a list, a map, a parameter list and a group go one step in, their closers to the column of the line that opened them"
  (check-stripped
    "set l ["
    "  1"
    "  [2"
    "    3]"
    "]"
    "set m #{"
    "  a 1"
    "  b 2"
    "}"
    "set long #("
    "  alpha: string"
    "  beta"
    ") -> string {$alpha}"
    "set y (str"
    "  upper"
    "  $alpha)"))

(test "brackets opened on one line indent once, and a line closing several goes to the column of the innermost"
  (check-stripped
    "set a (foo"
    "  (bar {"
    "    x"
    "  }))"
    "links (for point $points {"
    "  print $point"
    "})"))

(test "a line indented further than the statement above it goes on with it, one step in, and any other starts a statement"
  (check-indented
    "set a 1"
    "  b 2"
    "  c 3"
    "set f #() {"
    "  set d 4"
    "    e 5"
    "  print $e"
    "}")
  (check-equal? (joined '("set a 1" "  b 2" "  c 3" "print $c")) (indented "set a 1" "      b 2" "    c 3" "print $c"))
  (check-equal? (joined '("print {" "  set a 1" "  set b 2" "}")) (indented "print {" "set a 1" "set b 2" "}")))

(test "indenting a shifted block keeps which lines go on with a statement, as they were written"
  (check-equal? (joined '("set f #() {" "  set a 1" "    b 2" "  print $b" "}"))
                (indented "set f #() {" "        set a 1" "          b 2" "        print $b" "}")))

(test "a block opened on a line that closes one, or the docs before it, is indented from the statement they belong to"
  (check-stripped
    "set f #(name) {"
    "  if $name {"
    "    print $name} else {"
    "    print none}}")
  (check-stripped
    "set t #() {"
    "  'Sums.'"
    "  text '"
    "    Words."
    "  '} {"
    "  $sum}"))

(test "a condition wrapped over several lines gives its block no depth of its own"
  (check-indented
    "if (and $a"
    "  (or $b"
    "    (and $c $d))) {"
    "  print one"
    "}")
  (check-stripped
    "for [path size] ["
    "  (sample save"
    "    (media image {"
    "      png"
    "    }))] {"
    "  print $path"
    "}"))

(test "after a line that is only set NAME or a map's key, its value goes one step further in; a <flag> takes none"
  (check-stripped
    "set world.bots"
    "  (bots resize)"
    "set m #{"
    "  color"
    "    [0 1]"
    "  <ready>"
    "  [sheet] 1"
    "}")
  (check-equal? "set x\n  |" (after "set x|" "RET")))

(test "a line starting with else or elseif goes on with its if"
  (check-equal? (joined '("if $a {" "  print one" "}" "  else {print two}" "print three"))
                (indented "if $a {" "print one" "}" "else {print two}" "print three"))
  (check-equal? (joined '("set f #() {" "  if $a {1}" "    elseif $b {2}" "    else {3}" "}"))
                (indented "set f #() {" "if $a {1}" "elseif $b {2}" "else {3}" "}")))

(test "a list holds no statements, so none of its lines goes further in"
  (check-equal? (joined '("set l [" "  1" "  2" "  else" "]")) (indented "set l [" "1" "      2" "else" "]")))

(test "a comment is indented as a statement, and one indented further goes on with the statement above"
  (check-stripped "set f #() {" "  ;; a" "  set y 1 ;; b" "  ;; c" "}")
  (check-indented "set a 1" "  ;; more" "  b 2"))

(test "the docs of a set, a doc block and a schema go one step in from the statement, their closing quote at its column"
  (check-stripped
    "doc file {"
    "  'A file.'"
    "  text '"
    "    Its words."
    "  '"
    "}"
    "set add #(a b) '"
    "  Adds two numbers."
    "' {+ $a $b}"
    "export set defaults #() -> map '"
    "  The settings."
    "' {"
    "  #{a 1}"
    "}"
    "set escapes '"
    "  The characters."
    "' (maps from [])"
    "schema S '"
    "  A shape."
    "' {"
    "  a int"
    "}"))

(test "the docs written before a function's body are docs, as a doc block's text is"
  (check-stripped
    "export set close #(tag) {"
    "  '"
    "    The closing tag."
    "  '"
    "  text '"
    "    More of it."
    "  '"
    "} {"
    "  print $tag"
    "}"))

(test "docs keep the indentation their Markdown has past the statement's step"
  (check-indented "set f #() '" "  A list:" "" "  - one" "      code" "' {1}"))

(test "any other string's lines go after its quote, and keep what they are indented past it"
  (check-stripped "set x 'one" "       two" "       '" "print")
  (check-stripped "set f #() {" "  set y '" "         a" "         '" "}")
  (check-equal? (joined '("set x '" "       one" "         two" "       '"))
                (indented "set x '" "one" "         two" "'"))
  (check-equal? (joined '("set f #() {" "  set x 'a" "         b" "           c'" "}"))
                (indented "set f #() {" "      set x 'a" "             b" "               c'" "}")))

(test "a double- or triple-quoted string's lines stay as they are"
  (check-indented "set f #() {" "  set x \"one" "two $y" "      three\"" "  set z '''" "   raw" "      more" "'''" "}"))

(test "RET indents the line it starts, and keeps a line that goes on with a statement where it is"
  (check-equal? "set f #() {\n  |\n}" (after "set f #() {|\n}" "RET"))
  (check-equal? "set a 1\n  b 2\n  |" (after "set a 1\n  b 2|" "RET"))
  (check-equal? "set a 1\n  b 2\n\n|" (after "set a 1\n  b 2|" "RET RET"))
  (check-equal? "set a 1\n|" (after "set a 1|" "RET"))
  (check-equal? "set f #() {\n  print 1\n  |\n}" (after "set f #() {\n      print 1|\n}" "RET"))
  (check-equal? "if $a {1}\n  else {2}\n|" (after "if $a {1}\n  else {2}|" "RET"))
  (check-equal? "set x '''\n|a" (after "set x '''|a" "RET")))

(test "TAB moves a line to its one column"
  (check-equal? "set f #() {\n  |print\n}" (after "set f #() {\n|print\n}" "TAB"))
  (check-equal? "set f #() {\n  print\n}|" (after "set f #() {\n  print\n      }|" "TAB"))
  (check-equal? "set a 1\n  |b 2" (after "set a 1\n      |b 2" "TAB TAB"))
  (check-equal? "set a 1\n|b 2" (after "set a 1\n|b 2" "TAB")))

(test "a closing bracket typed first on its line moves to the column of the line that opened it; one typed later stays"
  (check-equal? "set f #() {\n  print 1\n}|" (after "set f #() {\n  print 1\n  |" "}"))
  (check-equal? "set f #() {\n  set l [\n    1\n  ]|" (after "set f #() {\n  set l [\n    1\n    |" "]"))
  (check-equal? "set f #() {\n  g (h)|" (after "set f #() {\n  g (h|" ")"))
  (check-equal? "set x '''\n    }|'''" (after "set x '''\n    |'''" "}")))

(test "with electric-pair and strict-balance, RET between { and } leaves an indented empty line between them"
  (options:set! electric-pair:mode #t)
  (options:set! strict-balance:mode #t)
  (check-equal? "set f #() {\n  |\n}" (after "set f #() |" "{ RET"))
  (check-equal? "set f #() {\n  if $a {\n    |\n  }\n}" (after "set f #() {\n  if $a |\n}" "{ RET"))
  (check-equal? "set l [\n  |\n]" (after "set l |" "[ RET"))
  (options:set! strict-balance:mode #f)
  (options:set! electric-pair:mode #f))

(test "a file-local step, as editorconfig sets it, is the step"
  (let ([b (buffers:make (buffers:free-name "s.ion") "set f #() {\nprint\n}")])
    (modes:set-major-mode ion:mode b)
    (buffers:with-buffer b (options:set-file-local! indentation:step 4))
    (indentation:lines! b)
    (check-equal? "set f #() {\n    print\n}" (document:text (buffers:document b)))))
