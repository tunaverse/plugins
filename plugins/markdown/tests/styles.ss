#!tuna
(import (tuna) (test) (markdown) (markdown-test commands))

(test "atx 1 on a line, as markdown-mode"
  (check-equal? '("Before.\n\n# Title|\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n\nTi|tle\n\nAfter.\n" "C-c C-s 1" '() '())))

(test "atx 3 on a line, as markdown-mode"
  (check-equal? '("Before.\n\n### Title|\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n\nTi|tle\n\nAfter.\n" "C-c C-s 3" '() '())))

(test "atx 6 replaces a heading, as markdown-mode"
  (check-equal? '("Before.\n\n###### Title|\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n\n## Ti|tle ##\n\nAfter.\n" "C-c C-s 6" '() '())))

(test "atx 2 on a region, as markdown-mode"
  (check-equal? '("Before.\n\nA \n\n## big|\n\n title\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n\nA ^big| title\n\nAfter.\n" "C-c C-s 2" '() '())))

(test "atx 1 on a blank line, as markdown-mode"
  (check-equal? '("Before.\n\n# |\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n|\nAfter.\n" "C-c C-s 1" '() '())))

(test "atx 2 symmetric, as markdown-mode"
  (check-equal? '("Before.\n\n## Title| ##\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n\nTi|tle\n\nAfter.\n" "C-c C-s 2" '() (list (cons markdown:asymmetric-header #f)))))

(test "setext 1, as markdown-mode"
  (check-equal? '("Before.\n\nTitle|\n=====\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n\nTi|tle\n\nAfter.\n" "C-c C-s !" '() '())))

(test "setext 2, as markdown-mode"
  (check-equal? '("Before.\n\nTitle|\n-----\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n\nTi|tle\n\nAfter.\n" "C-c C-s @" '() '())))

(test "setext 1 on a blank line asks, as markdown-mode"
  (check-equal? '("Before.\n\nHello|\n=====\n\nAfter.\n" ("") none #f)
    (markdown-test/commands:run "Before.\n\n|\n\nAfter.\n" "C-c C-s !" '("Hello") '())))

(test "setext 2 replaces atx, as markdown-mode"
  (check-equal? '("Before.\n\nTitle|\n-----\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n\n# Ti|tle\n\nAfter.\n" "C-c C-s @" '() '())))

(test "dwim after atx 1, as markdown-mode"
  (check-equal? '("# A\n\n# B|\n\n" () none #f)
    (markdown-test/commands:run "# A\n\nB|\n" "C-c C-s h" '() '())))

(test "dwim after setext, as markdown-mode"
  (check-equal? '("A\n===\n\nB|\n=\n\n" () none #f)
    (markdown-test/commands:run "A\n===\n\nB|\n" "C-c C-s h" '() '())))

(test "dwim with no heading, as markdown-mode"
  (check-equal? '("# Some B|\n\n" () none #f)
    (markdown-test/commands:run "Some B|\n" "C-c C-s h" '() '())))

(test "dwim C-u promotes, as markdown-mode"
  (check-equal? '("# A\n\n# B|\n\n" () none #f)
    (markdown-test/commands:run "# A\n\n## B|\n" "C-u C-c C-s h" '() '())))

(test "dwim C-u C-u demotes, as markdown-mode"
  (check-equal? '("# A\n\n### B|\n\n" () none #f)
    (markdown-test/commands:run "# A\n\n## B|\n" "C-u C-u C-c C-s h" '() '())))

(test "setext dwim with no heading, as markdown-mode"
  (check-equal? '("Some B|\n======\n\n" () none #f)
    (markdown-test/commands:run "Some B|\n" "C-c C-s H" '() '())))

(test "bold on a word, as markdown-mode"
  (check-equal? '("Before.\n\nfoo **b|ar** baz\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n\nfoo b|ar baz\n\nAfter.\n" "C-c C-s b" '() '())))

(test "bold on a region, as markdown-mode"
  (check-equal? '("foo **bar baz|** qux\n" () none #f)
    (markdown-test/commands:run "foo ^bar baz| qux\n" "C-c C-s b" '() '())))

(test "bold removed, as markdown-mode"
  (check-equal? '("foo |bar baz\n" () none #f)
    (markdown-test/commands:run "foo **b|ar** baz\n" "C-c C-s b" '() '())))

(test "bold empty, as markdown-mode"
  (check-equal? '("foo **|** baz\n" () none #f)
    (markdown-test/commands:run "foo | baz\n" "C-c C-s b" '() '())))

(test "bold region holding bold, as markdown-mode"
  (check-equal? '("a **b c d|** e\n" () none #f)
    (markdown-test/commands:run "a ^b **c** d| e\n" "C-c C-s b" '() '())))

(test "bold with underscores, as markdown-mode"
  (check-equal? '("foo __b|ar__ baz\n" () none #f)
    (markdown-test/commands:run "foo b|ar baz\n" "C-c C-s b" '() (list (cons markdown:bold-underscore #t)))))

(test "italic on a word, as markdown-mode"
  (check-equal? '("foo *b|ar* baz\n" () none #f)
    (markdown-test/commands:run "foo b|ar baz\n" "C-c C-s i" '() '())))

(test "italic removed, as markdown-mode"
  (check-equal? '("foo |bar baz\n" () none #f)
    (markdown-test/commands:run "foo *b|ar* baz\n" "C-c C-s i" '() '())))

(test "italic region, as markdown-mode"
  (check-equal? '("foo *bar baz|*\n" () none #f)
    (markdown-test/commands:run "foo ^bar baz|\n" "C-c C-s i" '() '())))

(test "italic with underscores, as markdown-mode"
  (check-equal? '("foo _b|ar_ baz\n" () none #f)
    (markdown-test/commands:run "foo b|ar baz\n" "C-c C-s i" '() (list (cons markdown:italic-underscore #t)))))

(test "strike on a word, as markdown-mode"
  (check-equal? '("foo ~~b|ar~~ baz\n" () none #f)
    (markdown-test/commands:run "foo b|ar baz\n" "C-c C-s s" '() '())))

(test "strike removed, as markdown-mode"
  (check-equal? '("foo |bar baz\n" () none #f)
    (markdown-test/commands:run "foo ~~b|ar~~ baz\n" "C-c C-s s" '() '())))

(test "code on a word, as markdown-mode"
  (check-equal? '("foo `b|ar` baz\n" () none #f)
    (markdown-test/commands:run "foo b|ar baz\n" "C-c C-s c" '() '())))

(test "code removed, as markdown-mode"
  (check-equal? '("foo b|ar baz\n" () none #f)
    (markdown-test/commands:run "foo `b|ar` baz\n" "C-c C-s c" '() '())))

(test "code on a region, as markdown-mode"
  (check-equal? '("foo `bar baz|` qux\n" () none #f)
    (markdown-test/commands:run "foo ^bar baz| qux\n" "C-c C-s c" '() '())))

(test "kbd on a word, as markdown-mode"
  (check-equal? '("press <kbd>C|tab</kbd> now\n" () none #f)
    (markdown-test/commands:run "press C|tab now\n" "C-c C-s k" '() '())))

(test "kbd removed, as markdown-mode"
  (check-equal? '("press C|tab now\n" () none #f)
    (markdown-test/commands:run "press <kbd>C|tab</kbd> now\n" "C-c C-s k" '() '())))

(test "code block on a blank line, as markdown-mode"
  (check-equal? '("Before.\n\n``` ruby\n|\n```\n\nAfter.\n" ("") none #f)
    (markdown-test/commands:run "Before.\n|\nAfter.\n" "C-c C-s C" '("ruby") '())))

(test "code block with no language, as markdown-mode"
  (check-equal? '("Before.\n\n```\n|\n```\n\nAfter.\n" ("") none #f)
    (markdown-test/commands:run "Before.\n\n|\n\nAfter.\n" "C-c C-s C" '(exit-input) '())))

(test "code block on a region, as markdown-mode"
  (check-equal? '("Before.\n\n``` python|\nx = 1\ny = 2\n```\n\nAfter.\n" ("") none #f)
    (markdown-test/commands:run "Before.\n\n^x = 1\ny = 2|\n\nAfter.\n" "C-c C-s C" '("python") '())))

(test "pre on a blank line, as markdown-mode"
  (check-equal? '("Before.\n\n    |\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n|\nAfter.\n" "C-c C-s p" '() '())))

(test "pre region, as markdown-mode"
  (check-equal? '("Before.\n\n    x = 1\n    y = 2|\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n\n^x = 1\ny = 2|\n\nAfter.\n" "C-c C-s P" '() '())))

(test "blockquote on a blank line, as markdown-mode"
  (check-equal? '("Before.\n\n> |\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n|\nAfter.\n" "C-c C-s q" '() '())))

(test "blockquote region, as markdown-mode"
  (check-equal? '("Before.\n\n> one\n>\n> two|\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n\n^one\n\ntwo|\n\nAfter.\n" "C-c C-s Q" '() '())))

(test "blockquote with a region, as markdown-mode"
  (check-equal? '("Before.\n\n> one\n> two|\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n\n^one\ntwo|\n\nAfter.\n" "C-c C-s q" '() '())))

(test "blockquote in a list, as markdown-mode"
  (check-equal? '("- a\n\n  \n    > |\n\n" () none #f)
    (markdown-test/commands:run "- a\n\n  |\n" "C-c C-s q" '() '())))

(test "hr on a blank line, as markdown-mode"
  (check-equal? '("Before.\n\n-------------------------------------------------------------------------------|\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n|\nAfter.\n" "C-c C-s -" '() '())))

(test "hr replaces an hr, as markdown-mode"
  (check-equal? '("Before.\n\n-------------------------------------------------------------------------------|\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n\n* * |*\n\nAfter.\n" "C-c C-s -" '() '())))

(test "hr C-u last string, as markdown-mode"
  (check-equal? '("Before.\n\n* * * * *|\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n|\nAfter.\n" "C-u C-c C-s -" '() '())))

(test "foldable block, as markdown-mode"
  (check-equal? '("Before.\n\n<details>\n<summary>| </summary>\n</details>\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n|\nAfter.\n" "C-c C-s F" '() '())))

(test "foldable block region, as markdown-mode"
  (check-equal? '("Before.\n\n<details>\n<summary>| </summary>\ntext\nmore\n</details>\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n\n^text\nmore|\n\nAfter.\n" "C-c C-s F" '() '())))

(test "checkbox on an item, as markdown-mode"
  (check-equal? '("- [ ] a|\n- b\n" () none #f)
    (markdown-test/commands:run "- a|\n- b\n" "C-c C-s [" '() '())))

(test "checkbox on a line, as markdown-mode"
  (check-equal? '("Before.\n\n  * [ ] text|\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n\ntext|\n\nAfter.\n" "C-c C-s [" '() '())))

(test "checkbox on a task item, as markdown-mode"
  (check-equal? '("- [ ] a|\n" () none #f)
    (markdown-test/commands:run "- [ ] a|\n" "C-c C-s [" '() '())))

(test "checkbox on an ordered item, as markdown-mode"
  (check-equal? '("1. [ ] a|\n" () none #f)
    (markdown-test/commands:run "1. a|\n" "C-c C-s [" '() '())))

(test "italic of a word with a middle dot, as markdown-mode"
  (check-equal? '("*a·b|*\n" () none #f)
    (markdown-test/commands:run "a·b|\n" "C-c C-s i" '() '())))

(test "atx 1 on a two-line setext heading, as markdown-mode"
  (check-equal? '("a\n\n# b|\n\n" () none #f)
    (markdown-test/commands:run "a\nb|\n===\n" "C-c C-s 1" '() '())))

(test "atx 2 on an atx heading a definition follows, as markdown-mode"
  (check-equal? '("## H|\n\n[r]: https://x.example\n" () none #f)
    (markdown-test/commands:run "# H|\n[r]: https://x.example\n" "C-c C-s 2" '() '())))
