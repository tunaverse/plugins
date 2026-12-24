#!tuna
(import (tuna) (test) (markdown) (markdown-test commands))

(test "footnote at the end, as markdown-mode"
  (check-equal? '("# A\n\nSee[^1] now.\n\n# B\n\nText.\n\n[^1]: |" () none #f)
    (markdown-test/commands:run-unmarked "# A\n\nSee| now.\n\n# B\n\nText.\n" "C-c C-s f" '() '())))

(test "footnote takes the next number, as markdown-mode"
  (check-equal? '("See[^4] now.[^3]\n\n[^3]: x\n[^a]: y\n\n[^4]: |" () none #f)
    (markdown-test/commands:run-unmarked "See| now.[^3]\n\n[^3]: x\n[^a]: y\n" "C-c C-s f" '() '())))

(test "footnote in a buffer with no final line break, as markdown-mode"
  (check-equal? '("See[^1] now.\n\n[^1]: |" () none #f)
    (markdown-test/commands:run-unmarked "See| now." "C-c C-s f" '() '())))

(test "footnote before the next heading, as markdown-mode"
  (check-equal? '("# A\n\nSee[^1] now.\n\n[^1]: |\n\n# B\n\nText.\n" () none #f)
    (markdown-test/commands:run-unmarked "# A\n\nSee| now.\n\n# B\n\nText.\n" "C-c C-s f" '() (list (cons markdown:footnote-location 'header)))))

(test "footnote after the block, as markdown-mode"
  (check-equal? '("# A\n\nSee[^1] now.\nMore.\n\n[^1]: |\n\nNext.\n" () none #f)
    (markdown-test/commands:run-unmarked "# A\n\nSee| now.\nMore.\n\nNext.\n" "C-c C-s f" '() (list (cons markdown:footnote-location 'immediately)))))

(test "footnote at the end of the subtree, as markdown-mode"
  (check-equal? '("# A\n\nSee[^1] now.\n\n## A1\n\nx\n\n[^1]: |\n\n# B\n" () none #f)
    (markdown-test/commands:run-unmarked "# A\n\nSee| now.\n\n## A1\n\nx\n\n# B\n" "C-c C-s f" '() (list (cons markdown:footnote-location 'subtree)))))

(test "footnote, return, footnote, as markdown-mode"
  (check-equal? '("See[^1][^2] now.\n\n[^1]: \n\n[^2]: |" () none #f)
    (markdown-test/commands:run-unmarked "See| now.\n" "C-c C-s f C-c C-d C-c C-s f" '() '())))

(test "footnote, undo, footnote, as markdown-mode"
  (check-equal? '("See[^2] now.\n\n[^2]: |" () none #f)
    (markdown-test/commands:run-unmarked "See| now.\n" "C-c C-s f C-_ C-c C-s f" '() '())))

(test "footnote after an indented definition, as markdown-mode"
  (check-equal? '("See[^1] now.\n\n   [^4]: x\n\n[^1]: |" () none #f)
    (markdown-test/commands:run-unmarked "See| now.\n\n   [^4]: x\n" "C-c C-s f" '() '())))

(test "footnote after a line of spaces, as markdown-mode"
  (check-equal? '("See[^1] now.\n\n   \n[^1]: |" () none #f)
    (markdown-test/commands:run-unmarked "See| now.\n\n   " "C-c C-s f" '() '())))

(test "footnote before a heading right after the text, as markdown-mode"
  (check-equal? '("See[^1] now.\n\n[^1]: |\n\n# B\n" () none #f)
    (markdown-test/commands:run-unmarked "See| now.\n# B\n" "C-c C-s f" '() (list (cons markdown:footnote-location 'header)))))

(test "footnote counts a footnote in code, as markdown-mode"
  (check-equal? '("See[^8] now.\n\n```\n[^7]: x\n```\n\n[^8]: |" () none #f)
    (markdown-test/commands:run-unmarked "See| now.\n\n```\n[^7]: x\n```\n" "C-c C-s f" '() '())))

(test "footnote after a number too long for a fixnum, as markdown-mode"
  (check-equal? '("See[^123456789012345678901234567891] now.\n\n[^123456789012345678901234567890]: x\n\n[^123456789012345678901234567891]: |" () none #f)
    (markdown-test/commands:run-unmarked "See| now.\n\n[^123456789012345678901234567890]: x\n" "C-c C-s f" '() '())))

(test "footnote counts a footnote in front matter, as markdown-mode"
  (check-equal? '("---\n[^5]: x\n---\nSee[^6] now.\n\n[^6]: |" () none #f)
    (markdown-test/commands:run-unmarked "---\n[^5]: x\n---\nSee| now.\n" "C-c C-s f" '() '())))

(test "footnote counts a footnote under a definition with no address, as markdown-mode"
  (check-equal? '("[r]: \n\n[^5]: x\n\nSee [^6].\n\n[^6]: |" () none #f)
    (markdown-test/commands:run-unmarked "[r]: \n\n[^5]: x\n\nSee |.\n" "C-c C-s f" '() '())))
