#!tuna
(import (tuna) (test) (database shown) (database rows))

(test "a cell's text has a letter for each of the value's, with marks for blanks at the ends, tabs and line breaks"
  (check-equal? "··a⇥b↵c d·" (cell-text 'text "  a\tb\nc d " #f))
  (check-equal? '((0 . 2) (3 . 4) (5 . 6) (9 . 10)) (cell-breaks 'text "  a\tb\nc d " "··a⇥b↵c d·"))
  (check-equal? '() (cell-breaks 'text "⇥·" "⇥·"))
  (check-equal? "true" (cell-text 'boolean "t" #f))
  (check-equal? "t" (cell-text 'text "t" #f)))

(test "a cell shows at most 160 letters, and an ellipsis where there is more"
  (check-equal? 160 (string-length (cell-text 'text (make-string 160 #\a) #f)))
  (check-equal? (string-append (make-string 160 #\a) "…") (cell-text 'text (make-string 161 #\a) #f))
  (check-equal? "ab…" (cell-text 'text "ab" 9000))
  (check-equal? "" (cell-text 'binary #vu8(1 2) 9000)))

(test "a word stands for a value that is not there, is empty, is binary or was cut"
  (check-equal? '("NULL" "empty" "binary, 3 B" "binary, 221 kB" "4.0 MB" "not UTF-8" #f)
    (list (cell-word #f #f) (cell-word "" #f) (cell-word #vu8(1 2 3) #f) (cell-word #vu8(1) 226000) (cell-word "a" 4212733) (cell-word (make-damaged #vu8(255)) #f) (cell-word "a" #f))))

(test "copied text is the value alone, and among others quoted where a tab, a break or a quotation mark is in it"
  (check-equal? "a\tb" (copied-text '(("a\tb")) '(text)))
  (check-equal? "NULL" (copied-text '((#f)) '(text)))
  (check-equal? "\"a\tb\"\tNULL\n\"say \"\"x\"\"\"\t\\x01ff\n" (copied-text '(("a\tb" #f) ("say \"x\"" #vu8(1 255))) '(text binary))))

(test "numbers are grouped, and sizes short"
  (check-equal? '("0" "999" "1,000" "-12,345" "2,104,118") (map grouped '(0 999 1000 -12345 2104118)))
  (check-equal? '("1 row" "0 rows" "2 entries") (list (plural 1 "row") (plural 0 "row") (plural 2 "entry" "entries")))
  (check-equal? '("12 B" "18 kB" "1.9 MB" "412 MB" "1.0 GB") (map size-text '(12 18241 2000000 432000000 1073741824))))

(test "JSON is laid out with its numbers and the order and repetition of its keys as they were"
  (check-equal? "{\n  \"b\": 1.00,\n  \"a\": [],\n  \"b\": {\n    \"x\": \"},\\\"\"\n  }\n}" (json-layout "{\"b\":1.00, \"a\":[ ], \"b\":{\"x\":\"},\\\"\"}}"))
  (check-equal? "12" (json-layout " 12 "))
  (check-equal? "{\"a\": 1" (json-layout "{\"a\": 1"))
  (check-equal? "[1}" (json-layout "[1}")))

(test "JSON's keys, strings, numbers and words are told apart"
  (check-equal? '((1 4 key) (6 8 number) (10 13 key) (15 18 string) (20 23 key) (25 29 word))
    (json-colours "{\"a\": -1, \"b\": \"c\", \"d\": null}")))

(test "a letter that shows nothing or turns the text round is marked, and those a script is written with are left"
  (check-equal? "a▯cba▯" (cell-text 'text "a\x202E;cba\x200B;" #f))
  (check-equal? "می\x200C;روم" (cell-text 'text "می\x200C;روم" #f))
  (check-equal? "two lines" (one-line "two\nlines")))
