#!tuna
(import (tuna) (test) (test-runner) (ron) (auto-mode) (languages) (modes) (files) (buffers)
        (treesit) (treesit-test) (options) (hooks) (ask) (commands) (undo))

(define grammar-file (getenv "RON_GRAMMAR"))
(unless (and grammar-file (path-absolute? grammar-file) (file-regular? grammar-file))
  (error 'ron "set RON_GRAMMAR to the absolute path of a trusted Stardust RON grammar"))

(languages:define-grammar ron (file grammar-file))
(languages:define-language "ron" (grammar ron))

(define (visit name text expected)
  (let ([path (treesit-test:home-file name)])
    (treesit-test:write-file! path text)
    (let ([b (files:visit path)])
      (check (eq? ron:mode (modes:major-mode b)))
      (treesit-test:runs-become b expected)
      b)))

(test "quoted keys and tag names take precedence over strings, even in hanging maps"
  (visit "keys.ron" "{a[;b 1 'age in years' 2 true false 'true' 'false'}\n"
    '(("a[;b" property) ("1" number) ("'age in years'" property) ("2" number)
      ("true" property) ("false" boolean) ("'true'" property) ("'false'" string)))
  (visit "hanging.ron" "{'first name' 'Ada'\n 'date of birth' 1815\n}\n"
    '(("'first name'" property) ("'Ada'" string) ("'date of birth'" property) ("1815" number)))
  (visit "tags.ron" "<staff !admin 'a b' ''don't''>\n"
    '(("staff" property) ("!" boolean) ("admin" property) ("'a b'" property) ("''don't''" property))))

(test "a scalar must fill the entire unquoted value"
  (visit "numbers.ron" "[0 -0 01 +3 1. 1.2e3 2E-5 -12.3E+4 1e false true null '1.2e3']\n"
    '(("0" number) ("-0" number) ("01" string) ("+3" string) ("1." string) ("1.2e3" number)
      ("2E-5" number) ("-12.3E+4" number) ("1e" string) ("false" boolean) ("true" boolean)
      ("null" constant.builtin) ("'1.2e3'" string)))
  (visit "values.ron" "date 2026 edition\nempty null\nref #link 42\nother #mute [one two]\n"
    '(("date" property) ("2026 edition" string) ("empty" property) ("null" constant.builtin)
      ("ref" property) ("#link" tag) ("42" number) ("other" property) ("#mute" tag) ("one" string) ("two" string))))

(test "layout sets string boundaries and only ordinary quotes expose escapes"
  (visit "lines.ron" "title Bagwell's ideas (notes)\nname Ada, Lovelace, ; note\n"
    '(("title" property) ("Bagwell's ideas (notes)" string) ("name" property) ("Ada, Lovelace" string)
      ("; note" comment)))
  (visit "list.ron" "[;first\n Ada Lovelace\n]\n"
    '((";first" comment) ("Ada Lovelace" string)))
  (visit "strings.ron" "[don't (x) \"hi\" '' 'a\\nb' ''don't'' 'a ; b']\n"
    '(("don't" string) ("(x)" string) ("\"hi\"" string) ("''" string)
      ("'a" string) ("\\n" (string.escape string)) ("b'" string) ("''don't''" string) ("'a ; b'" string))))

(define (faces-by-character b)
  (map (lambda (i) (treesit-test:runs b (fx+ i 1) (fx+ i 2)))
       (iota (string-length (treesit-test:text-of b)))))

(define (edit-and-undo left removed inserted right before after)
  (let* ([original (string-append left removed right)]
         [edited (string-append left inserted right)]
         [b (visit "edit.ron" original before)]
         [initial (faces-by-character b)]
         [start (fx+ 1 (string-length left))])
    (undo:with-edit-group b (buffers:replace! b start (fx+ start (string-length removed)) inserted))
    (check-equal? edited (treesit-test:text-of b))
    (let ([fresh (visit "fresh.ron" edited after)])
      (test-runner:wait-for-value (faces-by-character fresh) (lambda () (faces-by-character b)))
      (buffers:kill! fresh))
    (options:with ([ask:message-writer (lambda (text) (check-equal? "Undo" text))])
      (buffers:with-buffer b (commands:run undo:undo 1)))
    (check-equal? original (treesit-test:text-of b))
    (test-runner:wait-for-value initial (lambda () (faces-by-character b)))
    (buffers:kill! b)))

(test "changing a line value's role and undoing it match fresh visits"
  (edit-and-undo "active true" "" " story" "\n"
    '(("active" property) ("true" boolean))
    '(("active" property) ("true story" string)))
  (edit-and-undo "name a" "" " " ";b\n"
    '(("name" property) ("a;b" string))
    '(("name" property) ("a" string) (";b" comment)))
  (edit-and-undo "items [" "\n " "" "Ada Lovelace\n 42\n]\n"
    '(("items" property) ("Ada Lovelace" string) ("42" number))
    '(("items" property) ("Ada" string) ("Lovelace" string) ("42" number))))

(test "breaking a quote preserves the next member; breaking a fence absorbs it"
  (edit-and-undo "name 'café🙂" "'" "" "\nnext 2\n"
    '(("name" property) ("'café🙂'" string) ("next" property) ("2" number))
    '(("next" property) ("2" number)))
  (edit-and-undo "note '''\n ; text\n ''x''\n ''" "'" "" "\nnext 42\n"
    '(("note" property) ("'''\n ; text\n ''x''\n '''" string) ("next" property) ("42" number))
    '(("note" property) ("'''\n ; text\n ''x''\n ''\nnext 42\n" string))))

(test "a mode hook can enable punctuation and a user query can override a capture"
  (hooks:add! ron:mode-hook (lambda () (options:set-local! treesit:excluded-captures '())))
  (treesit-test:write-file! (treesit-test:home-file ".config/tuna/queries/ron/highlights.scm")
    "; extends\n(prefix) @keyword\n")
  (visit "custom.ron" "name Ada,\nitems [#link 42 false]\n"
    '(("name" property) ("Ada" string) ("," punctuation.delimiter) ("items" property)
      ("[" punctuation.bracket) ("#link" keyword) ("42" number) ("false" boolean) ("]" punctuation.bracket))))
