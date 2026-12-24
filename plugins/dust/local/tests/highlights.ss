#!tuna
(import (tuna) (test) (test-runner) (dust) (auto-mode) (languages) (modes) (files) (buffers)
        (treesit) (treesit-test) (options) (hooks) (ask) (commands) (undo))

(define grammar-file (getenv "DUST_GRAMMAR"))
(unless (and grammar-file (path-absolute? grammar-file) (file-regular? grammar-file))
  (error 'dust "set DUST_GRAMMAR to the absolute path of a trusted Stardust DUST grammar"))

(languages:define-grammar dust (file grammar-file))
(languages:define-language "dust" (grammar dust))

(define (visit name text expected)
  (let ([path (treesit-test:home-file name)])
    (treesit-test:write-file! path text)
    (let ([b (files:visit path)])
      (check (eq? dust:mode (modes:major-mode b)))
      (treesit-test:runs-become b expected)
      b)))

(test "comments do not occupy the head, binding, value or documentation positions"
  (visit "pairs.dust" "(;first\n def a ;value\n source ;next\n b 1 c true d (use x)) ;last\n"
    '((";first" comment) ("def" keyword) ("a" variable.definition) (";value" comment) (";next" comment)
      ("b" variable.definition) ("1" number) ("c" variable.definition) ("true" boolean)
      ("d" variable.definition) (";last" comment)))
  (visit "docs.dust" "(defmacro ;name\n hi ;doc\n ''don't'' [] 'body')\n(fn [x] 'literal')\n"
    '(("defmacro" keyword) (";name" comment) ("hi" function) (";doc" comment)
      ("''don't''" string.documentation) ("'body'" string) ("fn" keyword) ("'literal'" string)))
  (visit "worker.dust" "(events/defworker job event handler)\n(events/defworker event handler)\n"
    '(("events/defworker" keyword) ("job" variable.definition) ("events/defworker" keyword))))

(test "name groups, quoted keys and tags are properties, even when spelled like values"
  (visit "keys.dust" "{[name age] true false 'name' name /a 1 a[;b 2}\n{\n 'long key' null\n}\n"
    '(("name" property) ("age" property) ("true" property) ("false" boolean) ("'name'" property)
      ("/a" property) ("1" number) ("a[;b" property) ("2" number) ("'long key'" property) ("null" constant.builtin)))
  (visit "tags.dust" "(import <text/rope>)\n<staff !admin 'a b'>\n#link 42\n#mute (f x)\n"
    '(("import" keyword) ("text/rope" property) ("staff" property) ("!" boolean) ("admin" property)
      ("'a b'" property) ("#link" tag) ("42" number) ("#mute (f x)" comment))))

(test "a quoted template is one token; empty and multiline templates have a separate prefix"
  (visit "strings.dust" "'a\\nb'\n~'a ,(str 'x') b'\n~''\n~'''\n hi ,name\n '''\n"
    '(("'a" string) ("\\n" (string.escape string)) ("b'" string) ("~'a ,(str 'x') b'" string)
      ("~" punctuation.special) ("''" string) ("~" punctuation.special) ("'''\n hi ,name\n '''" string))))

(test "only complete index segments are numbers"
  (visit "indices.dust" "(get m /items/0/-1/01/-0)\n/a~1b\n/1,id\n"
    '(("items" property) ("0" number) ("-1" number) ("01" property) ("-0" property)
      ("a~1b" property) ("1" property))))

(define (faces-by-character b)
  (map (lambda (i) (treesit-test:runs b (fx+ i 1) (fx+ i 2)))
       (iota (string-length (treesit-test:text-of b)))))

(define (edit-and-undo left removed inserted right before after)
  (let* ([original (string-append left removed right)]
         [edited (string-append left inserted right)]
         [b (visit "edit.dust" original before)]
         [initial (faces-by-character b)]
         [start (fx+ 1 (string-length left))])
    (undo:with-edit-group b (buffers:replace! b start (fx+ start (string-length removed)) inserted))
    (check-equal? edited (treesit-test:text-of b))
    (let ([fresh (visit "fresh.dust" edited after)])
      (test-runner:wait-for-value (faces-by-character fresh) (lambda () (faces-by-character b)))
      (buffers:kill! fresh))
    (options:with ([ask:message-writer (lambda (text) (check-equal? "Undo" text))])
      (buffers:with-buffer b (commands:run undo:undo 1)))
    (check-equal? original (treesit-test:text-of b))
    (test-runner:wait-for-value initial (lambda () (faces-by-character b)))
    (buffers:kill! b)))

(test "changing only the head recolours the name and documentation"
  (edit-and-undo "(" "defn" "apply" " greet 'Hello.' [name] ~'Hi ,name,!')\n"
    '(("defn" keyword) ("greet" function) ("'Hello.'" string.documentation) ("~'Hi ,name,!'" string))
    '(("'Hello.'" string) ("~'Hi ,name,!'" string)))
  (edit-and-undo "(def" "query" "schema" " older [n] {find [?name]})\n"
    '(("defquery" keyword) ("older" function) ("find" property))
    '(("defschema" keyword) ("older" variable.definition) ("find" property))))

(test "inserting a head before a spaced definition clears the name and documentation faces"
  (edit-and-undo "(" "" "list" " defn f 'doc' [] 0)\n"
    '(("defn" keyword) ("f" function) ("'doc'" string.documentation) ("0" number))
    '(("'doc'" string) ("0" number)))
  (edit-and-undo "(  ;first\n   " "" "'x'" "   defn f 'doc' [] 0)\n"
    '((";first" comment) ("defn" keyword) ("f" function) ("'doc'" string.documentation) ("0" number))
    '((";first" comment) ("'x'" string) ("'doc'" string) ("0" number))))

(test "muted operands do not turn values into bindings or events into worker names"
  (for-each
    (lambda (prefix)
      (edit-and-undo "(def copy " "" (string-append prefix "0 ") "original)\n"
        '(("def" keyword) ("copy" variable.definition))
        `(("def" keyword) ("copy" variable.definition) (,prefix comment) ("0" (number comment))))
      (edit-and-undo "(def a 1 b 2 c " "" (string-append prefix "0 ") "a)\n"
        '(("def" keyword) ("a" variable.definition) ("1" number) ("b" variable.definition) ("2" number)
          ("c" variable.definition))
        `(("def" keyword) ("a" variable.definition) ("1" number) ("b" variable.definition) ("2" number)
          ("c" variable.definition) (,prefix comment) ("0" (number comment))))
      (edit-and-undo "(events/defworker event " "" prefix "old handler)\n"
        '(("events/defworker" keyword) ("event" variable.definition))
        `(("events/defworker" keyword) (,(string-append prefix "old") comment))))
    '("\\" "#mute "))
  (edit-and-undo "(events/defworker worker event handler  " "" "extra" "   )\n"
    '(("events/defworker" keyword) ("worker" variable.definition))
    '(("events/defworker" keyword)))
  (visit "active.dust" "(def a #link 1 b `name c 2)\n"
    '(("def" keyword) ("a" variable.definition) ("#link" tag) ("1" number) ("b" variable.definition)
      ("`" punctuation.special) ("c" variable.definition) ("2" number))))

(test "an unfinished string leaves the next definition coloured"
  (edit-and-undo "(def x 'Ada" "'" "" ")\n(def y 1)\n"
    '(("def" keyword) ("x" variable.definition) ("'Ada'" string) ("def" keyword) ("y" variable.definition) ("1" number))
    '(("def" keyword) ("y" variable.definition) ("1" number)))
  (edit-and-undo "(def text (str 'aé🙂" "" "中" "' '中𝄞'))\n"
    '(("def" keyword) ("text" variable.definition) ("'aé🙂'" string) ("'中𝄞'" string))
    '(("def" keyword) ("text" variable.definition) ("'aé🙂中'" string) ("'中𝄞'" string))))

(test "mute covers only the prefixed form and retains its inner faces"
  (edit-and-undo "(do " "\\" "" "(if true 'yes' 'no') (other x))\n"
    '(("do" keyword) ("\\(" comment) ("if" (keyword comment)) (" " comment) ("true" (boolean comment))
      (" " comment) ("'yes'" (string comment)) (" " comment) ("'no'" (string comment)) (")" comment))
    '(("do" keyword) ("if" keyword) ("true" boolean) ("'yes'" string) ("'no'" string))))

(test "a DUST hook enables references and calls without changing which names are keywords"
  (hooks:add! dust:mode-hook
    (lambda () (options:set-local! treesit:excluded-captures '(punctuation.bracket punctuation.delimiter))))
  (visit "calls.dust" "(rope/create text) (/ 10 2) (< n 1) (define defn x)\n"
    '(("rope/create" function.call) ("text" variable) ("/" function.call) ("10" number) ("2" number)
      ("<" function.call) ("n" variable) ("1" number) ("define" function.call) ("defn" variable) ("x" variable)))
  (edit-and-undo "(   ;head\n    " "" "list" "   ;next\n   defn f 'doc' [] 0)\n"
    '((";head" comment) (";next" comment) ("defn" keyword) ("f" function) ("'doc'" string.documentation) ("0" number))
    '((";head" comment) ("list" function.call) (";next" comment) ("defn" variable) ("f" variable)
      ("'doc'" string) ("0" number)))
  (edit-and-undo "(  " "" "'x'" "   worker value)\n"
    '(("worker" function.call) ("value" variable))
    '(("'x'" string) ("worker" variable) ("value" variable)))
  (edit-and-undo "[don't 'a ; b' a" "" " " ";b\n]\n"
    '(("don't" variable) ("'a ; b'" string) ("a;b" variable))
    '(("don't" variable) ("'a ; b'" string) ("a" variable) (";b" comment)))
  (edit-and-undo "/users/,id" "," "" "/name\n"
    '(("users" property) ("id" variable) ("name" property))
    '(("users" property) ("id/name" variable))))

(test "a user query overrides the shipped tag capture and leaves the other rules in place"
  (treesit-test:write-file! (treesit-test:home-file ".config/tuna/queries/dust/highlights.scm")
    "; extends\n(prefix) @keyword\n")
  (visit "custom.dust" "#link 1.2e3\n" '(("#link" keyword) ("1.2e3" number))))
