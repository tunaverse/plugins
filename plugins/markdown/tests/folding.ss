#!tuna
(import (tuna) (test) (test-user) (test-runner) (buffers) (views) (layout) (options) (tables) (hooks) (keys) (commands) (outline) (editing) (folding) (folding-test)
        (markdown) (markdown-test commands) (markdown-test source))

;; A case starts after a command that is no cycle, as each case run in
;; Emacs starts with no last command.
(define (run text keys . options)
  (commands:run keys:ignore)
  (let ([b (markdown-test/commands:show! text)])
    (for-each (lambda (o) (buffers:with-buffer b (options:set-local! (car o) (cdr o)))) options)
    (folding-test:press-all! (keys:sequence-keys keys))))

(test "tab folds, as markdown-mode"
  (check-equal? (list "# A…\n# C\nc\n" '((3 . 15)) 0 '("FOLDED") #f)
    (run "# |A\ntext\n## B\nb\n# C\nc\n" "TAB")))

(test "tab twice: children, as markdown-mode"
  (check-equal? (list "# A\ntext\n## B…\n## B2…\n# C\nc\n" '((13 . 24) (30 . 32)) 0 '("FOLDED" "CHILDREN") #f)
    (run "# |A\ntext\n## B\nb\n### B1\nx\n## B2\ny\n# C\nc\n" "TAB TAB")))

(test "tab thrice: subtree, as markdown-mode"
  (check-equal? (list "# A\ntext\n## B\nb\n### B1\nx\n## B2\ny\n# C\nc\n" '() 0 '("FOLDED" "CHILDREN" "SUBTREE") #f)
    (run "# |A\ntext\n## B\nb\n### B1\nx\n## B2\ny\n# C\nc\n" "TAB TAB TAB")))

(test "tab four times: folded, as markdown-mode"
  (check-equal? (list "# A…\n# C\nc\n" '((3 . 32)) 0 '("FOLDED" "CHILDREN" "SUBTREE" "FOLDED") #f)
    (run "# |A\ntext\n## B\nb\n### B1\nx\n## B2\ny\n# C\nc\n" "TAB TAB TAB TAB")))

(test "empty entry, as markdown-mode"
  (check-equal? (list "# Head\n" '() 0 '("EMPTY ENTRY") #f)
    (run "# He|ad\n" "TAB")))

(test "empty entry before a sibling, as markdown-mode"
  (check-equal? (list "# A\n# B\nb\n" '() 0 '("EMPTY ENTRY") #f)
    (run "# |A\n# B\nb\n" "TAB")))

(test "blank line before the next heading, as markdown-mode"
  (check-equal? (list "# A…\n# B\nb\n" '((3 . 9)) 0 '("FOLDED") #f)
    (run "# |A\ntext\n\n# B\nb\n" "TAB")))

(test "setext, as markdown-mode"
  (check-equal? (list "A…\n" '((1 . 19)) 0 '("FOLDED") #f)
    (run "|A\n===\ntext\n\nB\n---\nb\n" "TAB")))

(test "setext children, as markdown-mode"
  (check-equal? (list "A\n===\ntext\n\nB…\n" '((13 . 19)) 0 '("FOLDED" "CHILDREN") #f)
    (run "|A\n===\ntext\n\nB\n---\nb\n" "TAB TAB")))

(test "heading inside a code block is no heading, as markdown-mode"
  (check-equal? (list "# A…\n# B\n" '((3 . 19)) 0 '("FOLDED") #f)
    (run "# |A\n```\n# not\n```\nx\n# B\n" "TAB")))

(test "heading inside a code block, children, as markdown-mode"
  (check-equal? (list "# A\n```\n# not\n```\nx\n## B…\n" '((24 . 26)) 0 '("FOLDED" "CHILDREN") #f)
    (run "# |A\n```\n# not\n```\nx\n## B\nb\n" "TAB TAB")))

(test "shifttab overview, as markdown-mode"
  (check-equal? (list "pre\n# A…\n## A1…\n# B…\n" '((7 . 9) (15 . 17) (21 . 23)) 24 '("OVERVIEW") #f)
    (run "pre\n# A\na\n## A1\nx\n# B\nb\n|" "S-TAB")))

(test "shifttab contents, as markdown-mode"
  (check-equal? (list "pre\n# A…\n# B…\n" '((7 . 17) (21 . 23)) 24 '("OVERVIEW" "CONTENTS") #f)
    (run "pre\n# A\na\n## A1\nx\n# B\nb\n|" "S-TAB S-TAB")))

(test "shifttab show all, as markdown-mode"
  (check-equal? (list "pre\n# A\na\n## A1\nx\n# B\nb\n" '() 24 '("OVERVIEW" "CONTENTS" "SHOW ALL") #f)
    (run "pre\n# A\na\n## A1\nx\n# B\nb\n|" "S-TAB S-TAB S-TAB")))

(test "C-u TAB overview, as markdown-mode"
  (check-equal? (list "pre\n# A…\n## A1…\n# B…\n" '((7 . 9) (15 . 17) (21 . 23)) 24 '("OVERVIEW") #f)
    (run "pre\n# A\na\n## A1\nx\n# B\nb\n|" "C-u TAB")))

(test "overview with no level 1, as markdown-mode"
  (check-equal? (list "pre\n## A…\n### A1…\n## B…\n" '((8 . 10) (17 . 19) (24 . 26)) 27 '("OVERVIEW") #f)
    (run "pre\n## A\na\n### A1\nx\n## B\nb\n|" "S-TAB")))

(test "overview, front matter, as markdown-mode"
  (check-equal? (list "---\ntitle: x\n---\n# A…\n" '((20 . 22)) 23 '("OVERVIEW") #f)
    (run "---\ntitle: x\n---\n# A\na\n|" "S-TAB")))

(test "overview, heading in code, as markdown-mode"
  (check-equal? (list "# A…\n# B…\n" '((3 . 18) (22 . 24)) 25 '("OVERVIEW") #f)
    (run "# A\na\n```\n# no\n```\n# B\nb\n|" "S-TAB")))

(test "fold after children, not repeated, as markdown-mode"
  (check-equal? (list "# A…\n# C\n" '((3 . 15)) 0 '("FOLDED" "CHILDREN" "FOLDED") #f)
    (run "# |A\ntext\n## B\nb\n# C\n" "TAB TAB C-f C-b TAB")))

(test "tab on a folded heading opens to children, as markdown-mode"
  (check-equal? (list "# A\ntext\n## B…\n# C\n" '((13 . 15)) 0 '("FOLDED" "CHILDREN") #f)
    (run "# |A\ntext\n## B\nb\n# C\n" "TAB TAB")))

(test "subtree tab on child, as markdown-mode"
  (check-equal? (list "# A\ntext\n## B…\n# C\n" '((13 . 24)) 9 '("FOLDED") #f)
    (run "# A\ntext\n## |B\nb\n### B1\nx\n# C\n" "TAB")))

(test "last atx entry folds before the final newline, as markdown-mode"
  (check-equal? (list "# A\n# B…\n" '((7 . 9)) 4 '("FOLDED") #f)
    (run "# A\n# |B\nb\n" "TAB")))

(test "atx subtree to the end, as markdown-mode"
  (check-equal? (list "# A…\n" '((3 . 12)) 0 '("FOLDED") #f)
    (run "# |A\na\n## B\nb\n" "TAB")))

(test "atx children to the end, as markdown-mode"
  (check-equal? (list "# A\na\n## B…\n" '((10 . 12)) 0 '("FOLDED" "CHILDREN") #f)
    (run "# |A\na\n## B\nb\n" "TAB TAB")))

(test "setext alone to the end, as markdown-mode"
  (check-equal? (list "A…\n" '((1 . 10)) 0 '("FOLDED") #f)
    (run "|A\n===\ntext\n" "TAB")))

(test "setext then atx, as markdown-mode"
  (check-equal? (list "A…\n# B\nb\n" '((1 . 10)) 0 '("FOLDED") #f)
    (run "|A\n===\ntext\n# B\nb\n" "TAB")))

(test "children of an entry with no children, as markdown-mode"
  (check-equal? (list "# A\ntext\n# B\n" '() 0 '("FOLDED" "CHILDREN") #f)
    (run "# |A\ntext\n# B\n" "TAB TAB")))

(test "subtree after children with no children, as markdown-mode"
  (check-equal? (list "# A\ntext\n# B\n" '() 0 '("FOLDED" "CHILDREN" "SUBTREE") #f)
    (run "# |A\ntext\n# B\n" "TAB TAB TAB")))

(test "overview then tab on a heading, as markdown-mode"
  (check-equal? (list "# A…\n# C…\n" '((3 . 12) (16 . 18)) 0 '("OVERVIEW" "FOLDED") #f)
    (run "# |A\na\n## B\nb\n# C\nc\n" "S-TAB TAB")))

(test "C-u TAB twice, as markdown-mode"
  (check-equal? (list "# A…\n# C…\n" '((3 . 12) (16 . 18)) 19 '("OVERVIEW" "CONTENTS") #f)
    (run "# A\na\n## B\nb\n# C\nc\n|" "C-u TAB C-u TAB")))

(test "shifttab then C-u TAB, as markdown-mode"
  (check-equal? (list "# A…\n## B…\n# C…\n" '((3 . 5) (10 . 12) (16 . 18)) 19 '("OVERVIEW" "OVERVIEW") #f)
    (run "# A\na\n## B\nb\n# C\nc\n|" "S-TAB C-u TAB")))

(test "overview with blank lines, as markdown-mode"
  (check-equal? (list "# A…\n## B…\n# C…\n" '((3 . 7) (12 . 16) (20 . 22)) 23 '("OVERVIEW") #f)
    (run "# A\n\na\n\n## B\n\nb\n\n# C\nc\n|" "S-TAB")))

(test "contents with blank lines, as markdown-mode"
  (check-equal? (list "# A…\n# C…\n" '((3 . 16) (20 . 22)) 23 '("OVERVIEW" "CONTENTS") #f)
    (run "# A\n\na\n\n## B\n\nb\n\n# C\nc\n|" "S-TAB S-TAB")))

(test "tab with point at heading end, as markdown-mode"
  (check-equal? (list "# A…\n# B\n" '((3 . 8)) 0 '("FOLDED") #f)
    (run "# A|\ntext\n# B\n" "TAB")))

(test "tab on a closed atx heading, as markdown-mode"
  (check-equal? (list "# A #…\n# B\n" '((5 . 10)) 0 '("FOLDED") #f)
    (run "# |A #\ntext\n# B\n" "TAB")))

(test "folded then overview, as markdown-mode"
  (check-equal? (list "# A…\n# C…\n" '((3 . 12) (16 . 18)) 0 '("FOLDED" "OVERVIEW") #f)
    (run "# |A\na\n## B\nb\n# C\nc\n" "TAB S-TAB")))

(test "folded then contents, as markdown-mode"
  (check-equal? (list "# A…\n# C…\n" '((3 . 12) (16 . 18)) 0 '("FOLDED" "OVERVIEW" "CONTENTS") #f)
    (run "# |A\na\n## B\nb\n# C\nc\n" "TAB S-TAB S-TAB")))

(test "children then overview, as markdown-mode"
  (check-equal? (list "# A…\n## B…\n# C…\n" '((3 . 5) (10 . 21) (25 . 27)) 0 '("FOLDED" "CHILDREN" "OVERVIEW") #f)
    (run "# |A\na\n## B\nb\n### B1\nx\n# C\nc\n" "TAB TAB S-TAB")))

(test "overview then children of A, as markdown-mode"
  (check-equal? (list "# A\na\n## B…\n# C…\n" '((10 . 21) (25 . 27)) 0 '("OVERVIEW" "FOLDED" "CHILDREN") #f)
    (run "# |A\na\n## B\nb\n### B1\nx\n# C\nc\n" "S-TAB TAB TAB")))

(test "overview then tab twice on B, as markdown-mode"
  (check-equal? (list "# A…\n## B\nb\n### B1…\n# C…\n" '((3 . 5) (19 . 21) (25 . 27)) 6 '("OVERVIEW" "FOLDED" "CHILDREN") #f)
    (run "# A\na\n## |B\nb\n### B1\nx\n# C\nc\n" "S-TAB TAB TAB")))

(test "contents then tab on A, as markdown-mode"
  (check-equal? (list "# A\na\n## B…\n# C…\n" '((10 . 12) (16 . 18)) 0 '("OVERVIEW" "CONTENTS" "CHILDREN") #f)
    (run "# |A\na\n## B\nb\n# C\nc\n" "S-TAB S-TAB TAB")))

(test "second sibling at column 0, as markdown-mode"
  (check-equal? (list "# A\na\n# B…\n# C\n" '((9 . 11)) 6 '("FOLDED") #f)
    (run "# A\na\n|# B\nb\n# C\n" "TAB")))

(test "tab on a heading with a region, as markdown-mode"
  (run "# A\na\n# B|\nb\n# C\n" "C-SPC C-a")
  (check-equal? (list "# A\na\n# B…\n# C\n" '((9 . 11)) 6 '("FOLDED") #f) (folding-test:press-all! (list "TAB"))))

(test "shifttab before the first heading, as markdown-mode"
  (check-equal? (list "pre\n# A…\n" '((7 . 9)) 1 '("OVERVIEW") #f)
    (run "p|re\n# A\na\n" "S-TAB")))

(test "shifttab with no heading, as markdown-mode"
  (check-equal? (list "text\n" '() 2 '("OVERVIEW" "CONTENTS") #f)
    (run "te|xt\n" "S-TAB S-TAB")))

(test "TAB on a heading cycles whatever editing:tab-always-indent is, as markdown-mode"
  (check-equal? (list "# A…\n# B\n" '((3 . 5)) 0 '("FOLDED") #f)
    (run "# |A\na\n# B\n" "TAB" (cons editing:tab-always-indent #f))))

(test "a last entry with no final newline folds, where markdown-mode says EMPTY ENTRY"
  (check-equal? (list "# A\na\n# B…" '((9 . 11)) 6 '("FOLDED") #f) (run "# A\na\n# |B\nb" "TAB")))

(test "CHILDREN shows an entry's children in the outline, where markdown-mode shows every heading down to the first child's level"
  (check-equal? (list "# A\na\n### C…\n## B…\n" '((11 . 13) (18 . 28)) 0 '("FOLDED" "CHILDREN") #f)
    (run "# |A\na\n### C\nc\n## B\nb\n### D\nd\n" "TAB TAB")))

(test "CONTENTS shows the top level of the outline, where markdown-mode hides every heading of a file with no level-1 heading"
  (check-equal? (list "pre\n## A…\n## B…\n" '((8 . 19) (24 . 26)) 27 '("OVERVIEW" "CONTENTS") #f)
    (run "pre\n## A\na\n### A1\nx\n## B\nb\n|" "S-TAB S-TAB")))

(test "a setext heading of several lines folds after its first line, where markdown-mode's heading is the line above the underline"
  (check-equal? (list "# A\na\n\nPara one…\n" '((15 . 33)) 7 '("FOLDED") #f)
    (run "# A\na\n\nPara one\n|Para two\n===\ntext\n" "TAB")))

(test "a heading with one empty line after it says EMPTY ENTRY, where markdown-mode says CHILDREN at every press and changes nothing"
  (check-equal? (list "# A\n\n# B\nb\n" '() 0 '("EMPTY ENTRY" "EMPTY ENTRY" "EMPTY ENTRY") #f) (run "# |A\n\n# B\nb\n" "TAB TAB TAB")))

(test "TAB with two cursors indents or goes to each heading's start, folding nothing"
  (let ([b (markdown-test/commands:show! "# He|ad\ntext\n")])
    (views:add-cursor! (layout:selected-view) (+ (views:point (layout:selected-view)) 6))
    (check-equal? '() (list-ref (folding-test:press-all! (list "TAB")) 1))))

(test "TAB on a setext heading's underline cycles its entry, where markdown-mode raises Before first heading"
  (check-equal? (list "A…\n# B\n" '((1 . 10)) 0 '("FOLDED") #f) (run "A\n=|==\ntext\n# B\n" "TAB")))

(test "TAB on a last, empty heading with no final newline says EMPTY ENTRY, where markdown-mode says CHILDREN"
  (check-equal? (list "# A\na\n# B" '() 6 '("EMPTY ENTRY") #f) (run "# A\na\n# |B" "TAB")))

(test "keys typed in one batch act in their order: a character, then TAB twice"
  (commands:run keys:ignore)
  (markdown-test/commands:show! "# A|\na\n## B\nb\n")
  (check-equal? (list "# Ax\na\n## B…\n" '((11 . 13)) 0 '("FOLDED" "CHILDREN") #f)
    (folding-test:press-together! "x TAB TAB" 3)))

(test "S-TAB's state is each view's: a press in another view starts at OVERVIEW, where markdown-mode's would go on to SHOW ALL"
  (commands:run keys:ignore)
  (let* ([b (markdown-test/commands:show! "# |A\na\n## B\nb\n")] [other (views:make b)] [v (layout:selected-view)])
    (check-equal? '("OVERVIEW") (list-ref (folding-test:run-in! v markdown:shifttab) 3))
    (check-equal? '("CONTENTS") (list-ref (folding-test:run-in! v markdown:shifttab) 3))
    (check-equal? '("OVERVIEW") (list-ref (folding-test:run-in! other markdown:shifttab) 3))))

(test "TAB's state is each view's: a press in another view folds, where markdown-mode's would go on to SUBTREE"
  (commands:run keys:ignore)
  (let* ([b (markdown-test/commands:show! "# |A\na\n## B\nb\n")] [other (views:make b)] [v (layout:selected-view)])
    (check-equal? '("FOLDED") (list-ref (folding-test:run-in! v markdown:cycle) 3))
    (check-equal? '("CHILDREN") (list-ref (folding-test:run-in! v markdown:cycle) 3))
    (check-equal? '("FOLDED") (list-ref (folding-test:run-in! other markdown:cycle) 3))))

(test "TAB on a heading the buffer's outline does not list, as a server's outline may not, only moves to the heading"
  (let ([empty (lambda (b) (and (string=? (buffers:name b) "unlisted.md") (outline:make-outline b (buffers:version b) '())))])
    (hooks:add! outline:sources empty -20)
    (let ([b (markdown-test/source:settled (markdown-test/source:markdown-buffer "unlisted.md" "# Head\ntext\n"))])
      (views:set-buffer! (layout:selected-view) b)
      (views:set-point! (layout:selected-view) (+ (views:point (layout:selected-view)) 3))
      (check-equal? (list "# Head\ntext\n" '() 0 '() #f) (folding-test:press-all! (list "TAB"))))
    (hooks:remove! outline:sources empty)))

(test "a Markdown buffer opens with nothing folded"
  (markdown-test/commands:show! "# |A\na\n```\nx\n```\n")
  (check-equal? '() (folding-test:hidden (layout:selected-view))))

(test "S-TAB is markdown:shifttab, markdown-mode's markdown-shifttab"
  (check (eq? markdown:shifttab (tables:ref markdown:keymap "S-TAB" #f))))

(test "markdown:foldable-blocks, in folding:block-sources, gives the front matter, list items and code blocks, so C-c @ C-M-h hides each after its first line"
  (let ([b (markdown-test/commands:show! "---\nt: x\n---\n# |A\n\n- one\n  more\n- two\n\n```\ncode\n```\n\n    indented\n    code\n")])
    (buffers:with-buffer b (options:set-local! folding:mode #t))
    (check-equal? (list "---…\n# A\n\n- one…\n- two\n\n```…\n\n    indented…\n" '((3 . 12) (23 . 30) (41 . 50) (64 . 73)) 15
                        '("Hiding all blocks...done") #f)
      (folding-test:press-all! (list "C-c @ C-M-h")))))

(test "C-c @ C-h on a fence hides it after its first line, with folding:mode on"
  (let ([b (markdown-test/commands:show! "# A\n```\nco|de\nmore\n```\nz\n")])
    (buffers:with-buffer b (options:set-local! folding:mode #t))
    (check-equal? (list "# A\n```…\nz\n" '((7 . 21)) 21 '() #f) (folding-test:press-all! (list "C-c @ C-h")))))

(test "a character and TAB in one batch: TAB acts on the parse of the character's text"
  (let ([b (markdown-test/commands:show! "# A|\na\n# B\n")])
    (test-user:press-together! "x TAB")
    (test-runner:wait-until (lambda () (equal? "# Ax…\n# B\n" (folding-test:drawn (layout:selected-view)))))
    (check-equal? "|# Ax\na\n# B\n" (test-user:text))))

(test "a heading with two empty lines after it, as markdown-mode"
  (check-equal? (list "# A\n\n\n# B\nb\n" '() 0 '("FOLDED" "CHILDREN" "SUBTREE") #f) (run "# |A\n\n\n# B\nb\n" "TAB TAB TAB")))

(test "a heading with a line of blanks after it, as markdown-mode"
  (check-equal? (list "# A\n \t\n# B\nb\n" '() 0 '("FOLDED" "CHILDREN" "SUBTREE") #f) (run "# |A\n \t\n# B\nb\n" "TAB TAB TAB")))

(test "a last heading with one empty line after it says EMPTY ENTRY, where markdown-mode says CHILDREN"
  (check-equal? (list "# A\n# B\n\n" '() 4 '("EMPTY ENTRY") #f) (run "# A\n# |B\n\n" "TAB")))

(test "RET at a folded heading's end leaves the fold the plugin's, so SHOW ALL shows everything"
  (check-equal? (list "# A\n\nbody\n# B\nb\n" '() 4 '("FOLDED" "OVERVIEW" "CONTENTS" "SHOW ALL") #f)
    (run "# |A\nbody\n# B\nb\n" "TAB C-f C-f C-f RET S-TAB S-TAB S-TAB")))

(test "S-TAB on a list item moves it one level out, and on a plain line cycles the buffer's headings"
  (check-equal? (list "- a\n- b\n" '() 7 '() #f) (run "- a\n    - b|\n" "S-TAB"))
  (check-equal? (list "# A…\n" '((3 . 10)) 0 '("OVERVIEW") #f) (run "# A\na\nte|xt\n" "S-TAB")))
