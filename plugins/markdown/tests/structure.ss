#!tuna
(import (tuna) (test) (markdown) (markdown-test commands))

(test "next heading, as markdown-mode"
  (check-equal? '("# A\n\npara\n\n|## B\n\n## C\n" () none #f)
    (markdown-test/commands:run "# A\n\npa|ra\n\n## B\n\n## C\n" "C-c C-n" '() '())))

(test "previous heading, as markdown-mode"
  (check-equal? '("# A\n\n|## B\n\npara\n" () none #f)
    (markdown-test/commands:run "# A\n\n## B\n\npa|ra\n" "C-c C-p" '() '())))

(test "next item, as markdown-mode"
  (check-equal? '("- a\n|- b\n" () none #f)
    (markdown-test/commands:run "- a|\n- b\n" "C-c C-n" '() '())))

(test "next nested item, as markdown-mode"
  (check-equal? '("- a\n|    - b\n- c\n" () none #f)
    (markdown-test/commands:run "- a|\n    - b\n- c\n" "C-c C-n" '() '())))

(test "previous item, as markdown-mode"
  (check-equal? '("- a\n|- b\n" () none #f)
    (markdown-test/commands:run "- a\n- b|\n" "C-c C-p" '() '())))

(test "next same level, as markdown-mode"
  (check-equal? '("# A\n\n## B\n\n### x\n\n|## C\n" () none #f)
    (markdown-test/commands:run "# A\n\n## B|\n\n### x\n\n## C\n" "C-c C-f" '() '())))

(test "previous same level, as markdown-mode"
  (check-equal? '("# A\n\n|## B\n\n### x\n\n## C\n" () none #f)
    (markdown-test/commands:run "# A\n\n## B\n\n### x\n\n## C|\n" "C-c C-b" '() '())))

(test "next same level item, as markdown-mode"
  (check-equal? '("- a\n    - b\n|- c\n" () none #f)
    (markdown-test/commands:run "- a|\n    - b\n- c\n" "C-c C-f" '() '())))

(test "up heading, as markdown-mode"
  (check-equal? '("|# A\n\n## B\n\npara\n" () none #f)
    (markdown-test/commands:run "# A\n\n## B\n\npa|ra\n" "C-c C-u" '() '())))

(test "up heading twice, as markdown-mode"
  (check-equal? '("|# A\n\n## B\n\npara\n" () none "Already at top level of the outline")
    (markdown-test/commands:run "# A\n\n## B\n\npa|ra\n" "C-c C-u C-c C-u" '() '())))

(test "up item, as markdown-mode"
  (check-equal? '("|- a\n    - b\n" () none #f)
    (markdown-test/commands:run "- a\n    - b|\n" "C-c C-u" '() '())))

(test "setext next, as markdown-mode"
  (check-equal? '("x\n\n|A\n===\n\nB\n---\n" () none #f)
    (markdown-test/commands:run "x|\n\nA\n===\n\nB\n---\n" "C-c C-n" '() '())))

(test "demote subtree, as markdown-mode"
  (check-equal? '("Before.\n\n|## A\n\n### B\n\n# C\n" () none #f)
    (markdown-test/commands:run "Before.\n\n# A|\n\n## B\n\n# C\n" "C-c C-=" '() '())))

(test "demote right arrow, as markdown-mode"
  (check-equal? '("|## A\n\n### B\n\n" () none #f)
    (markdown-test/commands:run "# A|\n\n## B\n" "C-c <right>" '() '())))

(test "promote subtree, as markdown-mode"
  (check-equal? '("|# A\n\n## B\n\n## C\n" () none #f)
    (markdown-test/commands:run "## A|\n\n### B\n\n## C\n" "C-c C--" '() '())))

(test "promote level 1, as markdown-mode"
  (check-equal? '("A|\n\ntext\n" () none #f)
    (markdown-test/commands:run "# A|\n\ntext\n" "C-c C--" '() '())))

(test "demote level 6, as markdown-mode"
  (check-equal? '("###### A|\n" () none #f)
    (markdown-test/commands:run "###### A|\n" "C-c C-=" '() '())))

(test "demote closed atx, as markdown-mode"
  (check-equal? '("|### A\n\n#### B\n\n" () none #f)
    (markdown-test/commands:run "## A ##|\n\n### B ###\n" "C-c C-=" '() '())))

(test "demote stops at setext, as markdown-mode"
  (check-equal? '("|## A\n\nB\n---\n\n## C\n" () none #f)
    (markdown-test/commands:run "# A|\n\nB\n---\n\n## C\n" "C-c C-=" '() '())))

(test "promote setext 2, as markdown-mode"
  (check-equal? '("A|\n=\n\n" () none #f)
    (markdown-test/commands:run "A|\n---\n" "C-c C--" '() '())))

(test "demote setext 1, as markdown-mode"
  (check-equal? '("A|\n-\n\n" () none #f)
    (markdown-test/commands:run "A|\n===\n" "C-c C-=" '() '())))

(test "demote setext 2, as markdown-mode"
  (check-equal? '("### A|\n\n" () none #f)
    (markdown-test/commands:run "A|\n---\n" "C-c C-=" '() '())))

(test "promote setext 1, as markdown-mode"
  (check-equal? '("###### A|\n\n" () none #f)
    (markdown-test/commands:run "A|\n===\n" "C-c C--" '() '())))

(test "demote hr, as markdown-mode"
  (check-equal? '("Before.\n\n-------------------------------------------------------------------------------|\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n\n---|\n\nAfter.\n" "C-c C-=" '() '())))

(test "promote hr, as markdown-mode"
  (check-equal? '("Before.\n\n---------|\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n\n* * * * *|\n\nAfter.\n" "C-c C--" '() '())))

(test "demote item, as markdown-mode"
  (check-equal? '("- a\n    - b|\n- c\n" () none #f)
    (markdown-test/commands:run "- a\n- b|\n- c\n" "C-c C-=" '() '())))

(test "demote item with child, as markdown-mode"
  (check-equal? '("- a\n    - b|\n      more\n- c\n" () none #f)
    (markdown-test/commands:run "- a\n- b|\n  more\n- c\n" "C-c <right>" '() '())))

(test "promote item, as markdown-mode"
  (check-equal? '("- a\n- b|\n" () none #f)
    (markdown-test/commands:run "- a\n    - b|\n" "C-c C--" '() '())))

(test "demote bold, as markdown-mode"
  (check-equal? '("a __b|__ c\n" () none #f)
    (markdown-test/commands:run "a **b|** c\n" "C-c C-=" '() '())))

(test "promote italic, as markdown-mode"
  (check-equal? '("a _b|_ c\n" () none #f)
    (markdown-test/commands:run "a *b|* c\n" "C-c C--" '() '())))

(test "promote nothing, as markdown-mode"
  (check-equal? '("plain|\n" () none "Nothing to promote at point")
    (markdown-test/commands:run "plain|\n" "C-c C--" '() '())))

(test "alternative demote key, as markdown-mode"
  (check-equal? '("|## A\n\n" () none #f)
    (markdown-test/commands:run "# A|\n" "C-c C-x r" '() '())))

(test "alternative promote key, as markdown-mode"
  (check-equal? '("|# A\n\n" () none #f)
    (markdown-test/commands:run "## A|\n" "C-c C-x l" '() '())))

(test "move subtree up, as markdown-mode"
  (check-equal? '("|# B\n\nb\n# A\n\na\n\n" () none #f)
    (markdown-test/commands:run "# A\n\na\n\n# B|\n\nb\n" "C-c <up>" '() '())))

(test "move subtree down, as markdown-mode"
  (check-equal? '("# B\n\nb\n|# A\n\na\n\n" () none #f)
    (markdown-test/commands:run "# A|\n\na\n\n# B\n\nb\n" "C-c <down>" '() '())))

(test "move subtree with children, as markdown-mode"
  (check-equal? '("# A\n\n# C\n|# B\n\n## B1\n\n" () none #f)
    (markdown-test/commands:run "# A\n\n# B|\n\n## B1\n\n# C\n" "C-c <down>" '() '())))

(test "move item up, as markdown-mode"
  (check-equal? '("- b|\n- a\n- c\n" () none #f)
    (markdown-test/commands:run "- a\n- b|\n- c\n" "C-c <up>" '() '())))

(test "move item down, as markdown-mode"
  (check-equal? '("- b\n- a|\n- c\n" () none #f)
    (markdown-test/commands:run "- a|\n- b\n- c\n" "C-c <down>" '() '())))

(test "move item with child, as markdown-mode"
  (check-equal? '("- b\n- a|\n    - x\n" () none #f)
    (markdown-test/commands:run "- a|\n    - x\n- b\n" "C-c <down>" '() '())))

(test "move first item up, as markdown-mode"
  (check-equal? '("- a|\n- b\n" () none #f)
    (markdown-test/commands:run "- a|\n- b\n" "C-c <up>" '() '())))

(test "alternative move key, as markdown-mode"
  (check-equal? '("- b|\n- a\n" () none #f)
    (markdown-test/commands:run "- a\n- b|\n" "C-c C-x u" '() '())))

(test "mark subtree, as markdown-mode"
  (check-equal? '("# A\n\n|## B\n\ntext^\n\n## C\n" () none #f)
    (markdown-test/commands:run "# A\n\n## B\n\nte|xt\n\n## C\n" "C-c C-M-h" '() '())))

(test "indent region re-indents, as markdown-mode"
  (check-equal? '("  - a\n  bb\n  c\n\n```\n x\n```\nd|\n" () none #f)
    (markdown-test/commands:run "  - a\nb^b\nc\n\n```\n x\n```\nd|\n" "C-M-\\" '() '())))

(test "previous item from its start goes to the item before, where markdown-mode stays, its search finding the item at point"
  (check-equal? '("|- a\n- b\n" () none #f)
    (markdown-test/commands:run "- a\n|- b\n" "C-c C-p" '() '())))

(test "next heading after the last, as markdown-mode"
  (check-equal? '("# A\n\n## B\n\ntext\n|" () none #f)
    (markdown-test/commands:run "# A\n\n## B|\n\ntext\n" "C-c C-n" '() '())))

(test "tab with a region, as markdown-mode"
  (check-equal? '("- a\n  bb\n  c|\n" () none #f)
    (markdown-test/commands:run "- a\nb^b\nc|\n" "TAB" '() '())))

(test "move an item above an empty one, as markdown-mode"
  (check-equal? '("- a\n    - b|\n    - \n" () none #f)
    (markdown-test/commands:run "- a\n    - \n    - b|\n" "C-c <up>" '() '())))

(test "previous same level to an empty item, as markdown-mode"
  (check-equal? '("- a\n|    - \n    - b\n" () none #f)
    (markdown-test/commands:run "- a\n    - \n    - b|\n" "C-c C-b" '() '())))

(test "promote the first line of a two-line setext heading, as markdown-mode"
  (check-equal? '("a|\nb\n===\n" () none "Nothing to promote at point")
    (markdown-test/commands:run "a|\nb\n===\n" "C-c C--" '() '())))

(test "demote a two-line setext heading, as markdown-mode"
  (check-equal? '("a\n\n### b|\n\n" () none #f)
    (markdown-test/commands:run "a\nb|\n---\n" "C-c C-=" '() '())))

(test "promote a two-line setext heading of level 1, as markdown-mode"
  (check-equal? '("a\n\n###### b|\n\n" () none #f)
    (markdown-test/commands:run "a\nb|\n===\n" "C-c C--" '() '())))

(test "demoting a heading whose text ends in # keeps the #, which no blank separates from the text, as CommonMark reads it"
  (check-equal? '("|## C#\n\n" () none #f)
    (markdown-test/commands:run "# C#|\n" "C-c C-=" '() '())))
