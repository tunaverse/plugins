#!tuna
(import (tuna) (test) (markdown) (markdown-test commands))

(test "do checks a box, as markdown-mode"
  (check-equal? '("- [x] a|\n- [ ] b\n" () none #f)
    (markdown-test/commands:run "- [ ] a|\n- [ ] b\n" "C-c C-d" '() '())))

(test "do clears a box, as markdown-mode"
  (check-equal? '("- [ ] a|\n" () none #f)
    (markdown-test/commands:run "- [x] a|\n" "C-c C-d" '() '())))

(test "do clears an upper box, as markdown-mode"
  (check-equal? '("- [ ] a|\n" () none #f)
    (markdown-test/commands:run "- [X] a|\n" "C-c C-d" '() '())))

(test "do checks upper, as markdown-mode"
  (check-equal? '("- [X] a|\n" () none #f)
    (markdown-test/commands:run "- [ ] a|\n" "C-c C-d" '() (list (cons markdown:gfm-uppercase-checkbox #t)))))

(test "do adds a box to an item, as markdown-mode"
  (check-equal? '("- [ ] a|\n" () none #f)
    (markdown-test/commands:run "- a|\n" "C-c C-d" '() '())))

(test "do adds a box to a line, as markdown-mode"
  (check-equal? '("Before.\n\n  * [ ] text|\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n\ntext|\n\nAfter.\n" "C-c C-d" '() '())))

(test "do adds a box under an item, as markdown-mode"
  (check-equal? '("- [ ] a\ntext|\n" () none #f)
    (markdown-test/commands:run "- a\ntext|\n" "C-c C-d" '() '())))

(test "do on a link, as markdown-mode"
  (check-equal? '("see [x|](https://a.example) now\n" () none #f)
    (markdown-test/commands:run "see [x|](https://a.example) now\n" "C-c C-d" '() '())))

(test "do on a footnote marker, as markdown-mode"
  (check-equal? '("See [^1] now.\n\n[^1]: |The note.\n" () none #f)
    (markdown-test/commands:run-unmarked "See [^1|] now.\n\n[^1]: The note.\n" "C-c C-d" '() '())))

(test "do on a footnote's text, as markdown-mode"
  (check-equal? '("See [^1]| now.\n\n[^1]: The note.\n" () none #f)
    (markdown-test/commands:run-unmarked "See [^1] now.\n\n[^1]: The |note.\n" "C-c C-d" '() '())))

(test "do on a footnote's second line, as markdown-mode"
  (check-equal? '("See [^1]| now.\n\n[^1]: The note.\n    More.\n" () none #f)
    (markdown-test/commands:run-unmarked "See [^1] now.\n\n[^1]: The note.\n    Mo|re.\n" "C-c C-d" '() '())))

(test "do on an unreferenced footnote, as markdown-mode"
  (check-equal? '("See now.\n\n[^1]: The |note.\n" () none "Footnote marker ‘^1’ not found")
    (markdown-test/commands:run-unmarked "See now.\n\n[^1]: The |note.\n" "C-c C-d" '() '())))

(test "do on a footnote marker with no text, as markdown-mode"
  (check-equal? '("See [^1|] now.\n" () none "No definition found for footnote ‘^1’")
    (markdown-test/commands:run-unmarked "See [^1|] now.\n" "C-c C-d" '() '())))

(test "do on a defined reference, as markdown-mode"
  (check-equal? '("See [a][r] now.\n\n[r]: |https://x.example\n" () none #f)
    (markdown-test/commands:run "See [a|][r] now.\n\n[r]: https://x.example\n" "C-c C-d" '() '())))

(test "do on an undefined reference, as markdown-mode"
  (check-equal? '("# A\n\nSee [a][R] now.\n\n[r]: |\n\n# B\n" () none #f)
    (markdown-test/commands:run "# A\n\nSee [a|][R] now.\n\n# B\n" "C-c C-d" '() '())))

(test "do on an undefined collapsed reference, as markdown-mode"
  (check-equal? '("See [Ab][] now.\n\n[ab]: |\n" () none #f)
    (markdown-test/commands:run "See [Ab|][] now.\n" "C-c C-d" '() '())))

(test "do on a definition with one link, as markdown-mode"
  (check-equal? '("See |[a][r] now.\n\n[r]: https://x.example\n" () none #f)
    (markdown-test/commands:run "See [a][r] now.\n\n[r]: https://x|.example\n" "C-c C-d" '() '())))

(test "do on a definition a collapsed link uses, as markdown-mode"
  (check-equal? '("See |[r][] now.\n\n[r]: https://x.example\n" () none #f)
    (markdown-test/commands:run "See [r][] now.\n\n[r]: https://x|.example\n" "C-c C-d" '() '())))

(test "do on a definition with no link, as markdown-mode"
  (check-equal? '("See now.\n\n[r]: https://x|.example\n" () none "No links for reference r")
    (markdown-test/commands:run "See now.\n\n[r]: https://x|.example\n" "C-c C-d" '() '())))

(test "do on a reference defined after a quote, as markdown-mode"
  (check-equal? '("> q\n\n[r]: |https://x.example\n\nSee [a][r].\n" () none #f)
    (markdown-test/commands:run "> q\n\n[r]: https://x.example\n\nSee [a|][r].\n" "C-c C-d" '() '())))

(test "kill a definition after a quote, as markdown-mode"
  (check-equal? '("> q\n\n|\nSee [a][r].\n" () "https://x.example" #f)
    (markdown-test/commands:run "> q\n\n[r]: https://x|.example\n\nSee [a][r].\n" "C-c C-k" '() '())))

(test "return from a footnote right under its paragraph, as markdown-mode"
  (check-equal? '("See [^1]| now.\n[^1]: The note.\n" () none #f)
    (markdown-test/commands:run-unmarked "See [^1] now.\n[^1]: The |note.\n" "C-c C-d" '() '())))

(test "return to the marker in a footnote's own text, as markdown-mode"
  (check-equal? '("See.\n\n[^1]: The [^1]| note.\n" () none #f)
    (markdown-test/commands:run-unmarked "See.\n\n[^1]: The [^1] |note.\n" "C-c C-d" '() '())))

(test "return to a marker in a footnote nothing refers to, as markdown-mode"
  (check-equal? '("See.\n\n[^2]: Has [^1]| in it.\n\n[^1]: The note.\n" () none #f)
    (markdown-test/commands:run-unmarked "See.\n\n[^2]: Has [^1] in it.\n\n[^1]: The |note.\n" "C-c C-d" '() '())))

(test "return to the first marker, in a footnote nothing refers to, as markdown-mode"
  (check-equal? '("[^2]: Has [^1]| x.\n\nSee [^1] y.\n\n[^1]: The note.\n" () none #f)
    (markdown-test/commands:run-unmarked "[^2]: Has [^1] x.\n\nSee [^1] y.\n\n[^1]: The |note.\n" "C-c C-d" '() '())))

(test "return to a marker in code in a footnote nothing refers to, as markdown-mode"
  (check-equal? '("See.\n\n[^1]: The `[^1]|` note.\n" () none #f)
    (markdown-test/commands:run-unmarked "See.\n\n[^1]: The `[^1]` |note.\n" "C-c C-d" '() '())))

(test "return to a marker on a lazy line of a footnote nothing refers to, as markdown-mode"
  (check-equal? '("See.\n\n[^2]: Has\n[^1]| in it.\n\n[^1]: The note.\n" () none #f)
    (markdown-test/commands:run-unmarked "See.\n\n[^2]: Has\n[^1] in it.\n\n[^1]: The |note.\n" "C-c C-d" '() '())))

(test "return to a marker on a line indented two of a footnote nothing refers to, as markdown-mode"
  (check-equal? '("See.\n\n[^2]: Has\n  [^1]| in it.\n\n[^1]: The note.\n" () none #f)
    (markdown-test/commands:run-unmarked "See.\n\n[^2]: Has\n  [^1] in it.\n\n[^1]: The |note.\n" "C-c C-d" '() '())))

(test "return to a marker in a quoted footnote nothing refers to, as markdown-mode"
  (check-equal? '("See.\n\n> [^2]: Has [^1]| in it.\n\n[^1]: The note.\n" () none #f)
    (markdown-test/commands:run-unmarked "See.\n\n> [^2]: Has [^1] in it.\n\n[^1]: The |note.\n" "C-c C-d" '() '())))

(test "do twice on an undefined reference, as markdown-mode"
  (check-equal? '("See |[t][r] now.\n\n[r]: \n" () none #f)
    (markdown-test/commands:run "See [t][r|] now.\n" "C-c C-d C-c C-d" '() '())))

(test "do on a reference whose definition has no address, as markdown-mode"
  (check-equal? '("See [t][r] now.\n\n[r]: \n|" () none #f)
    (markdown-test/commands:run "See [t][r|] now.\n\n[r]: \n" "C-c C-d" '() '())))

(test "do on a reference whose definition follows a paragraph line, as markdown-mode"
  (check-equal? '("See [t][r] now.\nAlso\n[r]: |https://r.example\n" () none #f)
    (markdown-test/commands:run "See [t][r|] now.\nAlso\n[r]: https://r.example\n" "C-c C-d" '() '())))

(test "return from a footnote under a definition with no address, as markdown-mode"
  (check-equal? '("See [^1]| now.\n\n[r]: \n\n[^1]: The note.\n" () none #f)
    (markdown-test/commands:run-unmarked "See [^1] now.\n\n[r]: \n\n[^1]: The |note.\n" "C-c C-d" '() '())))

(test "go to a footnote under a definition with no address, as markdown-mode"
  (check-equal? '("See [^1] now.\n\n[r]: \n\n[^1]: |The note.\n" () none #f)
    (markdown-test/commands:run-unmarked "See [^1|] now.\n\n[r]: \n\n[^1]: The note.\n" "C-c C-d" '() '())))

(test "do on a marker of a label markdown-mode does not read, as markdown-mode"
  (check-equal? '("  * [ ] See [^a_b|] now.\n\n[^a_b]: note\n" () none #f)
    (markdown-test/commands:run-unmarked "See [^a_b|] now.\n\n[^a_b]: note\n" "C-c C-d" '() '())))
