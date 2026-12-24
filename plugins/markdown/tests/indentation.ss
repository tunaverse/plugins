#!tuna
(import (tuna) (test) (markdown) (markdown-test commands))

(test "tab 1, as markdown-mode"
  (check-equal? '("- a\n  |b\n" () none #f)
    (markdown-test/commands:run "- a\n|b\n" "TAB" '() '())))

(test "tab 2, as markdown-mode"
  (check-equal? '("- a\n    |b\n" () none #f)
    (markdown-test/commands:run "- a\n|b\n" "TAB TAB" '() '())))

(test "tab 3, as markdown-mode"
  (check-equal? '("- a\n        |b\n" () none #f)
    (markdown-test/commands:run "- a\n|b\n" "TAB TAB TAB" '() '())))

(test "tab 4, as markdown-mode"
  (check-equal? '("- a\n|b\n" () none #f)
    (markdown-test/commands:run "- a\n|b\n" "TAB TAB TAB TAB" '() '())))

(test "tab from a column not listed, as markdown-mode"
  (check-equal? '("- a\n|b\n" () none #f)
    (markdown-test/commands:run "- a\n   |b\n" "TAB" '() '())))

(test "tab nested list, as markdown-mode"
  (check-equal? '("- a\n    - b\n    |c\n" () none #f)
    (markdown-test/commands:run "- a\n    - b\n|c\n" "TAB" '() '())))

(test "tab plain, as markdown-mode"
  (check-equal? '("para\n    |b\n" () none #f)
    (markdown-test/commands:run "para\n|b\n" "TAB" '() '())))

(test "tab plain twice, as markdown-mode"
  (check-equal? '("para\n|b\n" () none #f)
    (markdown-test/commands:run "para\n|b\n" "TAB TAB" '() '())))

(test "tab on a heading, as markdown-mode"
  (check-equal? '("|# Head\n" () none #f)
    (markdown-test/commands:run "# He|ad\n" "TAB" '() '())))

(test "tab point inside text, as markdown-mode"
  (check-equal? '("- a\n  b|c\n" () none #f)
    (markdown-test/commands:run "- a\nb|c\n" "TAB" '() '())))

(test "del outdents, as markdown-mode"
  (check-equal? '("- a\n  |b\n" () none #f)
    (markdown-test/commands:run "- a\n    |b\n" "DEL" '() '())))

(test "del outdents twice, as markdown-mode"
  (check-equal? '("- a\n|b\n" () none #f)
    (markdown-test/commands:run "- a\n    |b\n" "DEL DEL" '() '())))

(test "del deletes, as markdown-mode"
  (check-equal? '("- a\n  |\n" () none #f)
    (markdown-test/commands:run "- a\n  b|\n" "DEL" '() '())))

(test "del at line start, as markdown-mode"
  (check-equal? '("- a|b\n" () none #f)
    (markdown-test/commands:run "- a\n|b\n" "DEL" '() '())))

(test "C-c > indents a region, as markdown-mode"
  (check-equal? '("- a\n^    b\n    c|\n" () none #f)
    (markdown-test/commands:run "- a\n^b\nc|\n" "C-c >" '() '())))

(test "C-c < outdents a region, as markdown-mode"
  (check-equal? '("- a\n    ^b\nc|\n" () none #f)
    (markdown-test/commands:run "- a\n    ^b\n    c|\n" "C-c <" '() '())))

(test "indent region skips code, as markdown-mode"
  (check-equal? '("  - a\nb\n\n```\n x\n```\nc|\n" () none #f)
    (markdown-test/commands:run "  - a\n^b\n\n```\n x\n```\nc|\n" "C-M-\\" '() '())))

(test "tab steps an empty item, as markdown-mode"
  (check-equal? '("- a\n            - |\n" () none #f)
    (markdown-test/commands:run "- a\n- |\n" "TAB TAB TAB" '() '())))

(test "shift a region with a blank line, as markdown-mode"
  (check-equal? '("- a\n^   b\n\n   c|\n" () none #f)
    (markdown-test/commands:run "- a\n^b\n   \nc|\n" "C-c >" '() '())))
