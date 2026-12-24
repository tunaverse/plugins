#!tuna
(import (tuna) (test) (test-user) (markdown) (markdown-test commands))

(test "C-c C-d aligns a table, as markdown-mode"
  (check-equal? '("x\n\n| a | bbbb |\n|---|------|\n| @c | d    |\n\ny\n" () none #f)
    (markdown-test/commands:run "x\n\n| a | bbbb |\n|-|-|\n| c@ | d |\n\ny\n" "C-c C-d" '() '() #\@)))

(test "C-c C-d on a footnote marker in a table goes to its text, as markdown-mode"
  (check-equal? '("| a | b[^1] |\n|-|-|\n\n[^1]: @n\n" () none #f)
    (markdown-test/commands:run-unmarked "| a | b[^1@] |\n|-|-|\n\n[^1]: n\n" "C-c C-d" '() '() #\@)))

(test "C-c C-d in a footnote's text on a table line returns to its marker, as markdown-mode"
  (check-equal? '("See [^1]@.\n\n[^1]: n\n    | a | b |\n" () none #f)
    (markdown-test/commands:run-unmarked "See [^1].\n\n[^1]: n\n    | a@ | b |\n" "C-c C-d" '() '() #\@)))

(test "C-c C-d on a reference link in a table goes to its definition, as markdown-mode"
  (check-equal? '("| a | [b][r] |\n|-|-|\n\n[r]: @https://x.example\n" () none #f)
    (markdown-test/commands:run "| a | [b@][r] |\n|-|-|\n\n[r]: https://x.example\n" "C-c C-d" '() '() #\@)))

(test "C-c C-d on a link in a table follows it, as markdown-mode"
  (test-user:take-page-calls!)
  (check-equal? '("| a | [b@](https://x.example) |\n|-|-|\n" () none #f)
    (markdown-test/commands:run "| a | [b@](https://x.example) |\n|-|-|\n" "C-c C-d" '() '() #\@))
  (check-equal? '(("tunaOpen" . "https://x.example"))
                (filter (lambda (call) (equal? (car call) "tunaOpen")) (test-user:take-page-calls!))))

(test "align follows left, right and centre colons, as markdown-mode"
  (check-equal? '("| a   |   b |  c  | d   |\n|:----|----:|:---:|-----|\n| eee | fff | @ggg | hhh |\n" () none #f)
    (markdown-test/commands:run "| a | b | c | d |\n|:-|-:|:-:|-|\n| eee | fff | ggg@ | hhh |\n" "C-c C-d" '() '() #\@)))

(test "a centred cell takes the smaller half of the padding first, as markdown-mode"
  (check-equal? '("| a |  b   |\n|---|:----:|\n| c | @dddd |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|---|:-:|\n| c | dddd@ |\n" "C-c C-d" '() '() #\@)))

(test "a column is as wide as its widest cell's display width, wide characters two columns each, as markdown-mode"
  (check-equal? '("| 日本 | b |\n|------|---|\n| @c    | d |\n" () none #f)
    (markdown-test/commands:run "| 日本 | b |\n|---|---|\n| c@ | d |\n" "C-c C-d" '() '() #\@)))

(test "centred and right-aligned cells pad by display width, as markdown-mode"
  (check-equal? '("|   a    |  b |\n|:------:|---:|\n| 日本語 | 中 |\n| @  x    |  y |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|:-:|--:|\n| 日本語 | 中 |\n| x@ | y |\n" "C-c C-d" '() '() #\@)))

(test "a flag and an emoji are two columns each, as markdown-mode"
  (check-equal? '("| \x1F1EF;\x1F1F5; | \x1F600; |\n|----|----|\n| @c  | d  |\n" () none #f)
    (markdown-test/commands:run "| \x1F1EF;\x1F1F5; | \x1F600; |\n|---|---|\n| c@ | d |\n" "C-c C-d" '() '() #\@)))

(test "a combining accent takes no column, as markdown-mode"
  (check-equal? '("| cafe\x301; | b |\n|------|---|\n| @c    | d |\n" () none #f)
    (markdown-test/commands:run "| cafe\x301; | b |\n|---|---|\n| c@ | d |\n" "C-c C-d" '() '() #\@)))

(test "a column moved past a wide one aligns by display width, as markdown-mode"
  (check-equal? '("| b | 日本 |\n|--:|------|\n| 2 | @1    |\n" () none #f)
    (markdown-test/commands:run "| 日本 | b |\n|---|--:|\n| 1@ | 2 |\n" "C-c <right>" '() '() #\@))
  (check-equal? '("| 日本 | a |\n|------|---|\n| @2    | 1 |\n" () none #f)
    (markdown-test/commands:run "| a | 日本 |\n|---|---|\n| 1 | 2@ |\n" "C-c <left>" '() '() #\@)))

(test "TAB aligns a wide column before moving, as markdown-mode"
  (check-equal? '("| 日本 | b |\n|------|---|\n| c    | @d |\n" () none #f)
    (markdown-test/commands:run "| 日本 | b |\n|---|---|\n| c@ | d |\n" "TAB" '() '() #\@)))

(test "rows keep their own number of cells, as markdown-mode"
  (check-equal? '("| a | b | c |\n|---|---|---|\n| @d |\n" () none #f)
    (markdown-test/commands:run "| a | b | c |\n|---|---|\n| d@ |\n" "C-c C-d" '() '() #\@)))

(test "an escaped pipe stays in its cell, as markdown-mode"
  (check-equal? '("| a\\|b | c |\n|------|---|\n| @d    | e |\n" () none #f)
    (markdown-test/commands:run "| a\\|b | c |\n|---|---|\n| d@ | e |\n" "C-c C-d" '() '() #\@)))

(test "a pipe in a code span stays in its cell, as markdown-mode"
  (check-equal? '("| `a|b` | c |\n|-------|---|\n| @d     | e |\n" () none #f)
    (markdown-test/commands:run "| `a|b` | c |\n|---|---|\n| d@ | e |\n" "C-c C-d" '() '() #\@)))

(test "every line takes the first line's indentation, as markdown-mode"
  (check-equal? '(" | a  |\n |----|\n | @bb |\n" () none #f)
    (markdown-test/commands:run " | a |\n   |---|\n| bb@ |\n" "C-c C-d" '() '() #\@)))

(test "a tab after a pipe is padding, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n| @c | d |\n" () none #f)
    (markdown-test/commands:run "|\ta | b |\n|---|---|\n| c@ | d |\n" "C-c C-d" '() '() #\@)))

(test "a table at the end of the text keeps having no final line break, as markdown-mode"
  (check-equal? '("| a   |\n|-----|\n| @bbb |" () none #f)
    (markdown-test/commands:run "| a |\n|---|\n| bbb@ |" "C-c C-d" '() '() #\@)))

(test "a table of delimiter rows only is an empty table, as markdown-mode"
  (check-equal? '("|---|\n|@--|\n" () none "Empty table")
    (markdown-test/commands:run "|---|\n|-@-|\n" "C-c C-d" '() '() #\@)))

(test "a lone pipe aligns to two, as markdown-mode"
  (check-equal? '("|@|\n" () none #f)
    (markdown-test/commands:run "|@\n" "C-c C-d" '() '() #\@)))

(test "an unaligned row of dashes and digits is data, as markdown-mode"
  (check-equal? '("| a  | b |\n| -1 | 2 |\n| @c  | d |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|-1|2|\n| c@ | d |\n" "C-c C-d" '() '() #\@)))

(test "only the table at point is aligned, as markdown-mode"
  (check-equal? '("| a |\n|---|\n| @b |\n\n| c    |\n|-|\n| d |\n" () none #f)
    (markdown-test/commands:run "| a |\n|---|\n| b@ |\n\n| c    |\n|-|\n| d |\n" "C-c C-d" '() '() #\@)))

(test "a task box in a cell is text of the cell, as markdown-mode"
  (check-equal? '("| a | @[ ] b |\n|---|-------|\n" () none #f)
    (markdown-test/commands:run "| a | [ ] b@ |\n|---|---|\n" "C-c C-d" '() '() #\@)))

(test "TAB aligns and moves to the next cell, as markdown-mode"
  (check-equal? '("x\n\n| a   | bb |\n|-----|:--:|\n| ccc | @d  |\n\ny\n" () none #f)
    (markdown-test/commands:run "x\n\n| a | bb |\n|---|:-:|\n| c@cc | d |\n\ny\n" "TAB" '() '() #\@)))

(test "TAB from the header's last cell passes over the delimiter row, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n| @c | d |\n" () none #f)
    (markdown-test/commands:run "| a | b@ |\n|---|---|\n| c | d |\n" "TAB" '() '() #\@)))

(test "TAB on the delimiter row goes to the next row, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n| @c | d |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|--@-|---|\n| c | d |\n" "TAB" '() '() #\@)))

(test "TAB past the last cell adds a row, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n| c | d |\n| @  |   |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| c | d@ |\n" "TAB" '() '() #\@)))

(test "TAB in a header alone adds a row, as markdown-mode"
  (check-equal? '("| a | b |\n| @  |   |\n" () none #f)
    (markdown-test/commands:run "| a | b@ |\n" "TAB" '() '() #\@)))

(test "TAB in a table in a list item, as markdown-mode"
  (check-equal? '("- item\n\n  | a | bb |\n  |---|----|\n  | c | @d  |\n" () none #f)
    (markdown-test/commands:run "- item\n\n  | a | bb |\n  |---|---|\n  | c@ | d |\n" "TAB" '() '() #\@)))

(test "TAB with alignment off only moves, as markdown-mode"
  (check-equal? '("| a | bb |\n|---|---|\n| c | @d |\n" () none #f)
    (markdown-test/commands:run "| a | bb |\n|---|---|\n| c@ | d |\n" "TAB" '() (list (cons markdown:table-align? #f)) #\@)))

(test "TAB in a fenced block indents, as markdown-mode"
  (check-equal? '("```\n    | a |b@\n```\n" () none #f)
    (markdown-test/commands:run "```\n| a |b@\n```\n" "TAB" '() '() #\@)))

(test "TAB in an HTML block moves between cells, as markdown-mode"
  (check-equal? '("<div>\n| a | @bb |\n|---|----|\n| c | d  |\n</div>\n" () none #f)
    (markdown-test/commands:run "<div>\n| a@ | bb |\n|-|-|\n| c | d |\n</div>\n" "TAB" '() '() #\@)))

(test "C-c C-d in an HTML block aligns the table, as markdown-mode"
  (check-equal? '("<div>\n| a | bb |\n|---|----|\n| @c | d  |\n</div>\n" () none #f)
    (markdown-test/commands:run "<div>\n| a | bb |\n|-|-|\n| c@ | d |\n</div>\n" "C-c C-d" '() '() #\@)))

(test "a pipe line under a paragraph line is a table, as markdown-mode"
  (check-equal? '("Some text\n| a | bc |\n| @  |    |\n" () none #f)
    (markdown-test/commands:run "Some text\n| a |bc@\n" "TAB" '() '() #\@)))

(test "TAB over a row of dashes and digits, as markdown-mode"
  (check-equal? '("| a  | b |\n| @-1 | 2 |\n| c  | d |\n" () none #f)
    (markdown-test/commands:run "| a | b@ |\n|-1|2|\n| c | d |\n" "TAB" '() '() #\@)))

(test "TAB from a right-aligned last cell adds a row, as markdown-mode"
  (check-equal? '("| a |   b |\n|---|----:|\n| c | ddd |\n| @  |     |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|---|--:|\n| c | ddd@ |\n" "TAB" '() '() #\@)))

(test "S-TAB moves to the previous cell, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n| @c | d |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| c | d@ |\n" "S-TAB" '() '() #\@)))

(test "S-TAB from a row's first cell goes to the header's last, as markdown-mode"
  (check-equal? '("| a | @b |\n|---|---|\n| c | d |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| @c | d |\n" "S-TAB" '() '() #\@)))

(test "S-TAB in the first cell raises, as markdown-mode"
  (check-equal? '("@| a | b |\n|---|---|\n| c | d |\n" () none "Cannot move to previous table cell")
    (markdown-test/commands:run "| a@ | b |\n|---|---|\n| c | d |\n" "S-TAB" '() '() #\@)))

(test "S-TAB in the first cell aligns before it raises, as markdown-mode"
  (check-equal? '("@| a | bbb |\n|---|-----|\n" () none "Cannot move to previous table cell")
    (markdown-test/commands:run "| a@ | bbb |\n|-|-|\n" "S-TAB" '() '() #\@)))

(test "S-TAB in an indented table, as markdown-mode"
  (check-equal? '("  | a | @b |\n  |---|---|\n  | c | d |\n" () none #f)
    (markdown-test/commands:run "  | a | b |\n  |---|---|\n  | @c | d |\n" "S-TAB" '() '() #\@)))

(test "RET on the header adds a row before the delimiter row, as markdown-mode"
  (check-equal? '("| a | b |\n| @  |   |\n|---|---|\n| c | d |\n" () none #f)
    (markdown-test/commands:run "| a@ | b |\n|---|---|\n| c | d |\n" "RET" '() '() #\@)))

(test "RET in the body moves to the next row, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n| c | d |\n| e | @f |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| c | d@ |\n| e | f |\n" "RET" '() '() #\@)))

(test "RET on the last row adds a row, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n| c | d |\n| @  |   |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| c@ | d |\n" "RET" '() '() #\@)))

(test "RET at a row's end breaks the line, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n| c | d |\n@\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| c | d |@\n" "RET" '() '() #\@)))

(test "RET at a row's start breaks the line, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n\n@| c | d |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n@| c | d |\n" "RET" '() '() #\@)))

(test "C-c S-<down> inserts a row above, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n| @  |   |\n| 1 | 2 |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| 1@ | 2 |\n" "C-c S-<down>" '() '() #\@)))

(test "C-u C-c S-<down> inserts a row below, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n| 1 | 2 |\n| @  |   |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| 1@ | 2 |\n" "C-u C-c S-<down>" '() '() #\@)))

(test "an inserted row takes no indentation and is not aligned, as markdown-mode"
  (check-equal? '("  | a | b |\n  |---|---|\n| @  |   |\n  | 1 | 2 |\n" () none #f)
    (markdown-test/commands:run "  | a | b |\n  |---|---|\n  | 1@ | 2 |\n" "C-c S-<down>" '() '() #\@)))

(test "C-c S-<up> kills the row, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n| 3@ | 4 |\n" () "| 1 | 2 |\n" #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| 1@ | 2 |\n| 3 | 4 |\n" "C-c S-<up>" '() '() #\@)))

(test "C-c S-<up> on the last row goes to the row above, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n| 1@ | 2 |\n" () "| 3 | 4 |\n" #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| 1 | 2 |\n| 3@ | 4 |\n" "C-c S-<up>" '() '() #\@)))

(test "C-c S-<up> on the last line with no line break, as markdown-mode"
  (check-equal? '("| a |\n|--@-|\n" () "| b |" #f)
    (markdown-test/commands:run "| a |\n|---|\n| b@ |" "C-c S-<up>" '() '() #\@)))

(test "C-c S-<up> on a table of one row on the first line, as markdown-mode"
  (check-equal? '("@" () "| a |\n" #f)
    (markdown-test/commands:run "| a@ |\n" "C-c S-<up>" '() '() #\@)))

(test "C-c S-<up> on a table of one row with no line break, as markdown-mode"
  (check-equal? '("@" () "| a |" #f)
    (markdown-test/commands:run "| a@ |" "C-c S-<up>" '() '() #\@)))

(test "C-c S-<up> twice kills both rows as one, as markdown-mode"
  (check-equal? '("| a |\n|---|\n| d@ |\n" () "| b |\n| c |\n" #f)
    (markdown-test/commands:run "| a |\n|---|\n| b@ |\n| c |\n| d |\n" "C-c S-<up> C-c S-<up>" '() '() #\@)))

(test "C-c <down> moves the row down, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n| 3 | 4 |\n| 1@ | 2 |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| 1@ | 2 |\n| 3 | 4 |\n" "C-c <down>" '() '() #\@)))

(test "C-c <up> moves the row up, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n| 3@ | 4 |\n| 1 | 2 |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| 1 | 2 |\n| 3@ | 4 |\n" "C-c <up>" '() '() #\@)))

(test "C-c <up> on the header changes nothing, as markdown-mode"
  (check-equal? '("| a@ | b |\n|---|---|\n| c | d |\n" () none #f)
    (markdown-test/commands:run "| a@ | b |\n|---|---|\n| c | d |\n" "C-c <up>" '() '() #\@)))

(test "C-c <down> on the last row raises, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n| c@ | d |\n" () none "Cannot move row further")
    (markdown-test/commands:run "| a | b |\n|---|---|\n| c@ | d |\n" "C-c <down>" '() '() #\@)))

(test "C-c S-<up> outside a table raises, as markdown-mode"
  (check-equal? '("text@\n" () none "Not at a table")
    (markdown-test/commands:run "text@\n" "C-c S-<up>" '() '() #\@)))

(test "C-c S-<right> inserts a column, as markdown-mode"
  (check-equal? '("| a |   | b |\n|---|---|--:|\n| 1 | @  | 2 |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|---|--:|\n| 1 | 2@ |\n" "C-c S-<right>" '() '() #\@)))

(test "C-c S-<right> with point before the first pipe, as markdown-mode"
  (check-equal? '("@|   | a |\n|---|---|\n" () none #f)
    (markdown-test/commands:run "@| a |\n|---|\n" "C-c S-<right>" '() '() #\@)))

(test "C-c S-<left> deletes a column, as markdown-mode"
  (check-equal? '("| a | c |\n|---|--:|\n| @1 | 3 |\n" () none #f)
    (markdown-test/commands:run "| a | b | c |\n|---|:-:|--:|\n| 1 | 2@ | 3 |\n" "C-c S-<left>" '() '() #\@)))

(test "C-c S-<left> on the last column, as markdown-mode"
  (check-equal? '("| a |\n|---|\n| @1 |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| 1 | 2@ |\n" "C-c S-<left>" '() '() #\@)))

(test "C-c <right> moves the column right, as markdown-mode"
  (check-equal? '("| b | a |\n|--:|---|\n| 2 | @1 |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|---|--:|\n| 1@ | 2 |\n" "C-c <right>" '() '() #\@)))

(test "C-c C-= moves the column right, as markdown-mode"
  (check-equal? '("| a | c | b |\n|---|---|---|\n| 1 | 3 | @2 |\n" () none #f)
    (markdown-test/commands:run "| a | b | c |\n|---|---|---|\n| 1 | 2@ | 3 |\n" "C-c C-=" '() '() #\@)))

(test "C-c <left> moves the column left, as markdown-mode"
  (check-equal? '("| b | a |\n|--:|---|\n| @2 | 1 |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|---|--:|\n| 1 | 2@ |\n" "C-c <left>" '() '() #\@)))

(test "C-c <left> in the first column raises before any edit, as markdown-mode"
  (check-equal? '("| a | bbbbb |\n|-|-|\n| c@ | d |\n" () none "Cannot move column further left")
    (markdown-test/commands:run "| a | bbbbb |\n|-|-|\n| c@ | d |\n" "C-c <left>" '() '() #\@)))

(test "C-c <right> in the last column raises, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n| c | d@ |\n" () none "Cannot move column further right")
    (markdown-test/commands:run "| a | b |\n|---|---|\n| c | d@ |\n" "C-c <right>" '() '() #\@)))

(test "an item's line is promoted before a table's column is moved, as markdown-mode"
  (check-equal? '("- x\n  | a@ | b |\n  |---|---|\n" () none #f)
    (markdown-test/commands:run "- x\n  | a@ | b |\n  |---|---|\n" "C-c <left>" '() '() #\@)))

(test "an item's line is moved before a table's row, as markdown-mode"
  (check-equal? '("- x\n  | a@ | b |\n  |---|---|\n" () none #f)
    (markdown-test/commands:run "- x\n  | a@ | b |\n  |---|---|\n" "C-c <up>" '() '() #\@)))

(test "C-c C-c t transposes, as markdown-mode"
  (check-equal? '("| a | @c | e |\n| b | d | f |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| c@ | d |\n| e | f |\n" "C-c C-c t" '() '() #\@)))

(test "transposing a ragged table, as markdown-mode"
  (check-equal? '("| a | @d |\n| b |   |\n| c |   |\n" () none #f)
    (markdown-test/commands:run "| a | b | c |\n| d@ |\n" "C-c C-c t" '() '() #\@)))

(test "transposing with alignment off, as markdown-mode"
  (check-equal? '("  | a | @c |\n| bb | d |\n" () none #f)
    (markdown-test/commands:run "  | a | bb |\n  |---|---|\n  | c@ | d |\n" "C-c C-c t" '() (list (cons markdown:table-align? #f)) #\@)))

(test "transposing drops a row of no cells, as markdown-mode"
  (check-equal? '("| @a |\n| b |\n" () none #f)
    (markdown-test/commands:run "|\n| a@ | b |\n" "C-c C-c t" '() '() #\@)))

(test "transposing drops a row of no cells between rows, as markdown-mode"
  (check-equal? '("| a | @c |\n| b | d |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|\n| c@ | d |\n" "C-c C-c t" '() '() #\@)))

(test "transposing a table of delimiter rows only, as markdown-mode"
  (check-equal? '("@" () none "Empty table")
    (markdown-test/commands:run "|---|\n|@--|\n" "C-c C-c t" '() '() #\@)))

(test "transposing a table of bare pipes, as markdown-mode"
  (check-equal? '("@" () none "Empty table")
    (markdown-test/commands:run "|\n|@\n" "C-c C-c t" '() '() #\@)))

(test "C-c C-c ^ a sorts alphabetically, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n@| b | 1 |\n| m | 3 |\n| z | 2 |\n" ("") none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| z@ | 2 |\n| b | 1 |\n| m | 3 |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "C-c C-c ^ A sorts in reverse, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n@| z | 1 |\n| b | 2 |\n| b | 3 |\n" ("") none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| b@ | 2 |\n| z | 1 |\n| b | 3 |\n" "C-c C-c ^" (list #\A) '() #\@)))

(test "C-c C-c ^ n sorts numerically, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n@| m | -3 |\n| q | x |\n| z | 2 |\n| b | 10 |\n" ("") none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| z | 2@ |\n| b | 10 |\n| m | -3 |\n| q | x |\n" "C-c C-c ^" (list #\n) '() #\@)))

(test "C-c C-c ^ N sorts numerically in reverse, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n@| b | 10 |\n| z | 2 |\n| m | 2 |\n" ("") none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| z | 2@ |\n| b | 10 |\n| m | 2 |\n" "C-c C-c ^" (list #\N) '() #\@)))

(test "sorting the region's rows, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n| z | 2 |\n@| a | 0 |\n| b | 1 |\n| m | 3 |\n" ("") none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| z | 2 |\n| ^b | 1 |\n| m | 3 |\n| a@ | 0 |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "sorting between delimiter rows, as markdown-mode"
  (check-equal? '("| a |\n|---|\n@| b |\n| z |\n|---|\n| m |\n| c |\n" ("") none #f)
    (markdown-test/commands:run "| a |\n|---|\n| z@ |\n| b |\n|---|\n| m |\n| c |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "sorting from before the first pipe asks for the column, as markdown-mode"
  (check-equal? '("| a | b |\n|---|---|\n@| b | 1 |\n| z | 2 |\n" ("" "") none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n@| z | 2 |\n| b | 1 |\n" "C-c C-c ^" (list "2" #\a) '() #\@)))

(test "sorting in a fenced block asks nothing and raises, as markdown-mode"
  (check-equal? '("```\n| b@ | 1 |\n| a | 2 |\n```\n" () none "Not at a table")
    (markdown-test/commands:run "```\n| b@ | 1 |\n| a | 2 |\n```\n" "C-c C-c ^" '() '() #\@)))

(test "sorting alphabetically leaves markup out of the keys, as markdown-mode"
  (check-equal? '("@| a |\n| **b** |\n| c |\n" ("") none #f)
    (markdown-test/commands:run "| **b** |\n| a@ |\n| c |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "sorting alphabetically leaves code markup out of the keys, as markdown-mode"
  (check-equal? '("@| a |\n| `b` |\n" ("") none #f)
    (markdown-test/commands:run "| `b` |\n| a@ |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "sorting alphabetically leaves a link's address out of the keys, as markdown-mode"
  (check-equal? '("| x |\n|---|\n@| [a](https://z.org) |\n| ab |\n" ("") none #f)
    (markdown-test/commands:run "| x |\n|---|\n| [a](https://z.org) |\n| ab@ |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "sorting alphabetically leaves a link's title out of the keys, as markdown-mode"
  (check-equal? '("| x |\n|---|\n@| [a](https://z.org \"z\") |\n| ab |\n" ("") none #f)
    (markdown-test/commands:run "| x |\n|---|\n| [a](https://z.org \"z\") |\n| ab@ |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "sorting alphabetically leaves <kbd> tags out of the keys, as markdown-mode"
  (check-equal? '("| x |\n|---|\n@| a |\n| <kbd>b</kbd> |\n" ("") none #f)
    (markdown-test/commands:run "| x |\n|---|\n| <kbd>b</kbd> |\n| a@ |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "sorting alphabetically by a <kbd> key's text, as markdown-mode"
  (check-equal? '("| x |\n|---|\n@| l |\n| <kbd>m</kbd> |\n" ("") none #f)
    (markdown-test/commands:run "| x |\n|---|\n| <kbd>m</kbd> |\n| l@ |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "sorting alphabetically leaves an empty <kbd></kbd> pair out of the keys, as markdown-mode"
  (check-equal? '("| x |\n|---|\n@| l |\n| <kbd></kbd>z |\n" ("") none #f)
    (markdown-test/commands:run "| x |\n|---|\n| <kbd></kbd>z |\n| l@ |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "sorting alphabetically leaves <kbd> tags in a code span out of the keys, as markdown-mode"
  (check-equal? '("| x |\n|---|\n@| l |\n| `<kbd>m</kbd>` |\n" ("") none #f)
    (markdown-test/commands:run "| x |\n|---|\n| `<kbd>m</kbd>` |\n| l@ |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "sorting alphabetically leaves <kbd> tags in bold text out of the keys, as markdown-mode"
  (check-equal? '("| x |\n|---|\n@| l |\n| **<kbd>m</kbd>** |\n" ("") none #f)
    (markdown-test/commands:run "| x |\n|---|\n| **<kbd>m</kbd>** |\n| l@ |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "sorting alphabetically keeps a <kbd> tag with an attribute in the keys, as markdown-mode"
  (check-equal? '("| x |\n|---|\n@| <kbd class=\"k\">m</kbd> |\n| l |\n" ("") none #f)
    (markdown-test/commands:run "| x |\n|---|\n| <kbd class=\"k\">m</kbd> |\n| l@ |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "sorting alphabetically keeps upper-case <KBD> tags in the keys, as markdown-mode"
  (check-equal? '("| x |\n|---|\n@| <KBD>m</KBD> |\n| l |\n" ("") none #f)
    (markdown-test/commands:run "| x |\n|---|\n| <KBD>m</KBD> |\n| l@ |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "sorting alphabetically keeps other tags in the keys, as markdown-mode"
  (check-equal? '("| x |\n|---|\n@| <span>c</span> |\n| b |\n" ("") none #f)
    (markdown-test/commands:run "| x |\n|---|\n| <span>c</span> |\n| b@ |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "sorting alphabetically keeps an HTML comment in the keys, as markdown-mode"
  (check-equal? '("| x |\n|---|\n@| 1 |\n| <!--c--> |\n" ("") none #f)
    (markdown-test/commands:run "| x |\n|---|\n| <!--c--> |\n| 1@ |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "sorting alphabetically keeps an HTML comment in the keys in an HTML block, as markdown-mode"
  (check-equal? '("<div>\n| x |\n|---|\n@| 1 |\n| <!--c--> |\n</div>\n" ("") none #f)
    (markdown-test/commands:run "<div>\n| x |\n|---|\n| <!--c--> |\n| 1@ |\n</div>\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "sorting alphabetically keeps a tag inside bold text in the keys, as markdown-mode"
  (check-equal? '("| x |\n|---|\n@| **<b>c</b>** |\n| b |\n" ("") none #f)
    (markdown-test/commands:run "| x |\n|---|\n| **<b>c</b>** |\n| b@ |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "sorting alphabetically keeps a tag inside italic text in the keys, as markdown-mode"
  (check-equal? '("| x |\n|---|\n@| *<b>c</b>* |\n| b |\n" ("") none #f)
    (markdown-test/commands:run "| x |\n|---|\n| *<b>c</b>* |\n| b@ |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "sorting alphabetically keeps a tag after a link in the keys, as markdown-mode"
  (check-equal? '("| x |\n|---|\n@| [a](u)<b>c</b> |\n| ab |\n" ("") none #f)
    (markdown-test/commands:run "| x |\n|---|\n| [a](u)<b>c</b> |\n| ab@ |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "sorting alphabetically keeps a tag before a link in the keys, as markdown-mode"
  (check-equal? '("| x |\n|---|\n@| <b>c</b>[a](u) |\n| <b>c</b>a |\n" ("") none #f)
    (markdown-test/commands:run "| x |\n|---|\n| <b>c</b>[a](u) |\n| <b>c</b>a@ |\n" "C-c C-c ^" (list #\a) '() #\@)))

(test "C-c C-c | converts comma-separated lines, as markdown-mode"
  (check-equal? '("@| a | b   |\n| c | d e |\n" () none #f)
    (markdown-test/commands:run "^a,b\nc,\"d e\"\n@" "C-c C-c |" '() '() #\@)))

(test "C-c C-c | converts tab-separated lines, as markdown-mode"
  (check-equal? '("| @a | b c |\n| d | ee  |\n" () none #f)
    (markdown-test/commands:run "^a\tb c\nd\tee\n@" "C-c C-c |" '() '() #\@)))

(test "C-c C-c | converts blank-separated lines, as markdown-mode"
  (check-equal? '("| @a   | b |\n| ccc | d |\n" () none #f)
    (markdown-test/commands:run "^a b\nccc d@\n" "C-c C-c |" '() '() #\@)))

(test "C-u C-c C-c | forces commas, as markdown-mode"
  (check-equal? '("@| a b | c  |\n| d e | ff |\n" () none #f)
    (markdown-test/commands:run "^a b,c\nd e,ff\n@" "C-u C-c C-c |" '() '() #\@)))

(test "C-u C-u C-c C-c | forces tabs, as markdown-mode"
  (check-equal? '("| @a,b | cc |\n| d   | ee |\n" () none #f)
    (markdown-test/commands:run "^a,b\tcc\nd\tee\n@" "C-u C-u C-c C-c |" '() '() #\@)))

(test "C-u 2 C-c C-c | splits at two blanks, as markdown-mode"
  (check-equal? '("| @a b | c   |\n| d   | e f |\n" () none #f)
    (markdown-test/commands:run "^a b  c\nd  e f\n@" "C-u 2 C-c C-c |" '() '() #\@)))

(test "C-c C-s t inserts a table, as markdown-mode"
  (check-equal? '("x\n\n| @  |   |\n|---|---|\n|   |   |\n|   |   |\n\n" ("" "" "") none #f)
    (markdown-test/commands:run "x\n\n@\n" "C-c C-s t" (list "3" "2" "") '() #\@)))

(test "C-c C-s t with left alignment, as markdown-mode"
  (check-equal? '("| @  |   |\n|:--|:--|\n|   |   |\n\n" ("" "" "") none #f)
    (markdown-test/commands:run "@\n" "C-c C-s t" (list "2" "2" "l") '() #\@)))

(test "C-c C-s t with right alignment, as markdown-mode"
  (check-equal? '("| @  |   |\n|--:|--:|\n|   |   |\n\n" ("" "" "") none #f)
    (markdown-test/commands:run "@\n" "C-c C-s t" (list "2" "2" "r") '() #\@)))

(test "C-c C-s t with centred columns, as markdown-mode"
  (check-equal? '("| @  |   |   |\n|:-:|:-:|:-:|\n|   |   |   |\n\n" ("" "" "") none #f)
    (markdown-test/commands:run "@\n" "C-c C-s t" (list "2" "3" "c") '() #\@)))

(test "C-c C-s t of one row has no delimiter row, as markdown-mode"
  (check-equal? '("| @  |   |\n\n" ("" "" "") none #f)
    (markdown-test/commands:run "@\n" "C-c C-s t" (list "1" "2" "c") '() #\@)))

(test "C-c C-s t after blanks indents the table, as markdown-mode"
  (check-equal? '("  | @  |\n  |---|\n  |   |\n  \n" ("" "" "") none #f)
    (markdown-test/commands:run "  @\n" "C-c C-s t" (list "2" "1" "") '() #\@)))

(test "transposing keeps every cell of a row longer than the first, where markdown-mode keeps only the first row's width"
  (check-equal? '("| @a | b |\n|   | c |\n" () none #f)
    (markdown-test/commands:run "| a@ |\n| b | c |\n" "C-c C-c t" '() '() #\@)))

(test "transposing keeps a row of dashes and digits, which is data, where markdown-mode drops it as a separator"
  (check-equal? '("| @a | -1 |\n| b | 2  |\n" () none #f)
    (markdown-test/commands:run "| a@ | b |\n|---|---|\n|-1|2|\n" "C-c C-c t" '() '() #\@)))

(test "aligning writes the delimiter row with the header row's cell count, which GitHub requires; markdown-mode writes the widest row's"
  (check-equal? '("| a  |\n|----|\n| bb | @c |\n" () none #f)
    (markdown-test/commands:run "| a |\n|-|\n| bb | c@ |\n" "C-c C-d" '() '() #\@)))

(test "aligning completes a delimiter row shorter than its header"
  (check-equal? '("| a | b |\n|---|---|\n| @c |\n" () none #f)
    (markdown-test/commands:run "| a | b |\n|---|\n| c@ |\n" "C-c C-d" '() '() #\@)))

(test "C-c C-t a sets the column's alignment in the delimiter row, as markdown-ts-mode, and aligns the table while markdown:table-align? is on"
  (check-equal? '("| a | b |\n|:-:|---|\n| @c | d |\n" ("") none #f)
    (markdown-test/commands:run "| a | b |\n|---|---|\n| c@ | d |\n" "C-c C-t a" '(#\c) '() #\@))
  (check-equal? '("| a | b |\n|---|--:|\n| c | @d |\n" #f)
    (markdown-test/commands:run-command "| a | b |\n|---|---|\n| c | d@ |\n" markdown:table-align-column-right '() '() #\@)))

(test "C-c C-t a on a column the delimiter row lacks leaves it, as markdown-ts-mode; outside a table it raises"
  (check-equal? '("| a |\n|---|\n| b | c@ |\n" ("") none #f)
    (markdown-test/commands:run "| a |\n|---|\n| b | c@ |\n" "C-c C-t a" '(#\l) '() #\@))
  (check-equal? '("text@\n" "Not at a table")
    (markdown-test/commands:run-command "text@\n" markdown:table-align-column-left '() '() #\@)))
