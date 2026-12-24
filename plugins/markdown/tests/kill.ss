#!tuna
(import (tuna) (test) (markdown) (markdown-test commands))

(test "kill code, as markdown-mode"
  (check-equal? '("Before | after\n" () "code" #f)
    (markdown-test/commands:run "Before `co|de` after\n" "C-c C-k" '() '())))

(test "kill atx heading, as markdown-mode"
  (check-equal? '("Before.\n\n|\n\nAfter.\n" () "Head" #f)
    (markdown-test/commands:run "Before.\n\n## He|ad ##\n\nAfter.\n" "C-c C-k" '() '())))

(test "kill setext heading, as markdown-mode"
  (check-equal? '("Before.\n\n|\n\nAfter.\n" () "Head" #f)
    (markdown-test/commands:run "Before.\n\nHe|ad\n====\n\nAfter.\n" "C-c C-k" '() '())))

(test "kill hr, as markdown-mode means it: markdown-mode kills the text, then raises deleting the rule"
  (check-equal? '("Before.\n\n|\n\nAfter.\n" () "---" #f)
    (markdown-test/commands:run "Before.\n\n--|-\n\nAfter.\n" "C-c C-k" '() '())))

(test "kill bold, as markdown-mode"
  (check-equal? '("a | b\n" () "bold" #f)
    (markdown-test/commands:run "a **bo|ld** b\n" "C-c C-k" '() '())))

(test "kill italic, as markdown-mode"
  (check-equal? '("a | b\n" () "ital" #f)
    (markdown-test/commands:run "a *it|al* b\n" "C-c C-k" '() '())))

(test "kill strike, as markdown-mode"
  (check-equal? '("a | b\n" () "str" #f)
    (markdown-test/commands:run "a ~~st|r~~ b\n" "C-c C-k" '() '())))

(test "kill list item, as markdown-mode"
  (check-equal? '("- one\n|\n- three\n" () "- two" #f)
    (markdown-test/commands:run "- one\n- tw|o\n- three\n" "C-c C-k" '() '())))

(test "kill nothing, as markdown-mode"
  (check-equal? '("plain te|xt\n" () none "Nothing found at point to kill")
    (markdown-test/commands:run "plain te|xt\n" "C-c C-k" '() '())))

(test "kill an empty nested item, as markdown-mode"
  (check-equal? '("- a\n|\n" () "    - " #f)
    (markdown-test/commands:run "- a\n    - |\n" "C-c C-k" '() '())))

(test "kill the first line of a two-line setext heading, as markdown-mode"
  (check-equal? '("x\n\na|\nb\n===\n\nz\n" () none "Nothing found at point to kill")
    (markdown-test/commands:run "x\n\na|\nb\n===\n\nz\n" "C-c C-k" '() '())))

(test "kill the heading line of a two-line setext heading, as markdown-mode"
  (check-equal? '("x\n\na\n|\n\nz\n" () "b" #f)
    (markdown-test/commands:run "x\n\na\nb|\n===\n\nz\n" "C-c C-k" '() '())))

(test "kill an atx heading a definition follows, as markdown-mode"
  (check-equal? '("|\n[r]: https://x.example\n" () "H" #f)
    (markdown-test/commands:run "# H|\n[r]: https://x.example\n" "C-c C-k" '() '())))

(test "kill an inline link, as markdown-mode"
  (check-equal? '("See | now.\n" () "a *b*" #f)
    (markdown-test/commands:run "See [a *b*](https://x.example \"T\")| now.\n" "C-c C-k" '() '())))

(test "kill an image, as markdown-mode"
  (check-equal? '("See | now.\n" () "a" #f)
    (markdown-test/commands:run "See ![a](p.png)| now.\n" "C-c C-k" '() '())))

(test "kill a full reference, as markdown-mode"
  (check-equal? '("See | now.\n\n[r]: https://x.example\n" () "a" #f)
    (markdown-test/commands:run "See [a|][r] now.\n\n[r]: https://x.example\n" "C-c C-k" '() '())))

(test "kill an angle autolink, as markdown-mode"
  (check-equal? '("See | now.\n" () "https://x.example" #f)
    (markdown-test/commands:run "See <https://x.exa|mple> now.\n" "C-c C-k" '() '())))

(test "kill an email autolink, as markdown-mode"
  (check-equal? '("See | now.\n" () "a@b.example" #f)
    (markdown-test/commands:run "See <a@b.exa|mple> now.\n" "C-c C-k" '() '())))

(test "kill a link in bold, as markdown-mode"
  (check-equal? '("See **|** now.\n" () "a" #f)
    (markdown-test/commands:run "See **[a](u)|** now.\n" "C-c C-k" '() '())))

(test "kill a link in a list item, as markdown-mode"
  (check-equal? '("- see | now\n" () "x" #f)
    (markdown-test/commands:run "- see [x|](https://a.example) now\n" "C-c C-k" '() '())))

(test "kill a wiki link, as markdown-mode"
  (check-equal? '("See | now.\n" () "Page" #f)
    (markdown-test/commands:run "See [[Pa|ge]] now.\n" "C-c C-k" '() (list (cons markdown:dialect (cons 'wiki-links (markdown:dialect)))))))

(test "kill a reference definition, as markdown-mode"
  (check-equal? '("See [a][r] now.\n\n|\n\nAfter.\n" () "https://x.example" #f)
    (markdown-test/commands:run "See [a][r] now.\n\n[r]: https://x|.example \"T\"\n\nAfter.\n" "C-c C-k" '() '())))

(test "kill a footnote from inside its marker, as markdown-mode"
  (check-equal? '("See | now.\n\nAfter.\n" () "The note.\n" #f)
    (markdown-test/commands:run-unmarked "See [^1|] now.\n\n[^1]: The note.\n\nAfter.\n" "C-c C-k" '() '())))

(test "kill a footnote from the start of its marker, as markdown-mode"
  (check-equal? '("See | now.\n\nAfter.\n" () "The note.\n" #f)
    (markdown-test/commands:run-unmarked "See |[^1] now.\n\n[^1]: The note.\n\nAfter.\n" "C-c C-k" '() '())))

(test "kill a footnote from just after its marker, as markdown-mode"
  (check-equal? '("See | now.\n\nAfter.\n" () "The note.\n" #f)
    (markdown-test/commands:run-unmarked "See [^1]| now.\n\n[^1]: The note.\n\nAfter.\n" "C-c C-k" '() '())))

(test "kill a footnote from its text, as markdown-mode"
  (check-equal? '("See  now.\n\n|After.\n" () "The note.\n    More.\n" #f)
    (markdown-test/commands:run-unmarked "See [^1] now.\n\n[^1]: The |note.\n    More.\n\nAfter.\n" "C-c C-k" '() '())))

(test "kill a footnote from its continuation line, as markdown-mode"
  (check-equal? '("See  now.\n\n|After.\n" () "The note.\n    More.\n" #f)
    (markdown-test/commands:run-unmarked "See [^1] now.\n\n[^1]: The note.\n    Mo|re.\n\nAfter.\n" "C-c C-k" '() '())))

(test "kill a footnote from a blank line after it, as markdown-mode"
  (check-equal? '("See  now.\n\n|After.\n" () "The note.\n" #f)
    (markdown-test/commands:run-unmarked "See [^1] now.\n\n[^1]: The note.\n|\nAfter.\n" "C-c C-k" '() '())))

(test "kill the last footnote of the buffer, as markdown-mode"
  (check-equal? '("See  now.\n|" () "The note.\n" #f)
    (markdown-test/commands:run-unmarked "See [^1] now.\n\n[^1]: The |note.\n" "C-c C-k" '() '())))

(test "kill an unreferenced footnote, as markdown-mode"
  (check-equal? '("See now.\n\n|After.\n" () "The note.\n" #f)
    (markdown-test/commands:run-unmarked "See now.\n\n[^1]: The |note.\n\nAfter.\n" "C-c C-k" '() '())))

(test "kill a footnote from its second marker, as markdown-mode"
  (check-equal? '("A[^n] B|.\n" () "The note.\n" #f)
    (markdown-test/commands:run-unmarked "A[^n] B[^n|].\n\n[^n]: The note.\n" "C-c C-k" '() '())))

(test "kill a footnote with two markers from its text, as markdown-mode"
  (check-equal? '("A B[^n].\n|" () "The note.\n" #f)
    (markdown-test/commands:run-unmarked "A[^n] B[^n].\n\n[^n]: The |note.\n" "C-c C-k" '() '())))

(test "kill a footnote right under its paragraph, as markdown-mode"
  (check-equal? '("See  now.\n|" () "The note.\n" #f)
    (markdown-test/commands:run-unmarked "See [^1] now.\n[^1]: The |note.\n" "C-c C-k" '() '())))

(test "kill a footnote whose text holds its marker, as markdown-mode"
  (check-equal? '("See.\n|\nAfter.\n" () "The  note.\n" #f)
    (markdown-test/commands:run-unmarked "See.\n[^1]: The [^1] |note.\n\nAfter.\n" "C-c C-k" '() '())))

(test "kill a footnote whose text holds its marker, after a blank line, as markdown-mode"
  (check-equal? '("See.\n\n|After.\n" () "The  note.\n" #f)
    (markdown-test/commands:run-unmarked "See.\n\n[^1]: The [^1] |note.\n\nAfter.\n" "C-c C-k" '() '())))

(test "kill a footnote from the marker in its text, as markdown-mode"
  (check-equal? '("See.\n\n|After.\n" () "The  note.\n" #f)
    (markdown-test/commands:run-unmarked "See.\n\n[^1]: The [^1|] note.\n\nAfter.\n" "C-c C-k" '() '())))

(test "kill a footnote whose text starts with its marker, as markdown-mode"
  (check-equal? '("See.\n\n|After.\n" () "note.\n" #f)
    (markdown-test/commands:run-unmarked "See.\n\n[^1]: [^1] |note.\n\nAfter.\n" "C-c C-k" '() '())))

(test "kill a footnote whose marker is in a footnote nothing refers to, as markdown-mode"
  (check-equal? '("See.\n\n[^2]: Has  in it.\n\n|After.\n" () "The note.\n" #f)
    (markdown-test/commands:run-unmarked "See.\n\n[^2]: Has [^1] in it.\n\n[^1]: The |note.\n\nAfter.\n" "C-c C-k" '() '())))

(test "kill a footnote whose first marker is in a footnote nothing refers to, as markdown-mode"
  (check-equal? '("[^2]: Has  x.\n\nSee [^1] y.\n\n|After.\n" () "The note.\n" #f)
    (markdown-test/commands:run-unmarked "[^2]: Has [^1] x.\n\nSee [^1] y.\n\n[^1]: The |note.\n\nAfter.\n" "C-c C-k" '() '())))

(test "kill the last footnote of a buffer with no final line break, as markdown-mode"
  (check-equal? '("See  now.\n|" () "The note." #f)
    (markdown-test/commands:run-unmarked "See [^1] now.\n\n[^1]: The |note." "C-c C-k" '() '())))

(test "kill from a marker the last footnote of a buffer with no final line break, as markdown-mode"
  (check-equal? '("See | now.\n" () "The note." #f)
    (markdown-test/commands:run-unmarked "See [^1|] now.\n\n[^1]: The note." "C-c C-k" '() '())))

(test "kill an unreferenced footnote at the end of a buffer with no final line break, as markdown-mode"
  (check-equal? '("See.\n|" () "The note." #f)
    (markdown-test/commands:run-unmarked "See.\n\n[^1]: The |note." "C-c C-k" '() '())))

(test "kill a footnote ending in its own marker at the end of a buffer with no final line break, as markdown-mode"
  (check-equal? '("See.\n|" () "The " #f)
    (markdown-test/commands:run-unmarked "See.\n\n[^1]: The [^1]|" "C-c C-k" '() '())))

(test "kill a footnote whose marker is on a lazy line of a footnote nothing refers to, as markdown-mode"
  (check-equal? '("See.\n\n[^2]: Has\n in it.\n\n|After.\n" () "The note.\n" #f)
    (markdown-test/commands:run-unmarked "See.\n\n[^2]: Has\n[^1] in it.\n\n[^1]: The |note.\n\nAfter.\n" "C-c C-k" '() '())))

(test "kill a definition with no address, as markdown-mode"
  (check-equal? '("See [t][r] now.\n\n|" () "" #f)
    (markdown-test/commands:run "See [t][r] now.\n\n[r]: |\n" "C-c C-k" '() '())))

(test "kill a footnote right under a definition with no address, as markdown-mode"
  (check-equal? '("See  now.\n\n[r]:\n|" () "The note.\n" #f)
    (markdown-test/commands:run-unmarked "See [^1] now.\n\n[r]:\n[^1]: The |note.\n" "C-c C-k" '() '())))

(test "kill a footnote whose marker is alone on the line above, as markdown-mode"
  (check-equal? '("See.\n|" () "The note.\n" #f)
    (markdown-test/commands:run-unmarked "See.\n[^1]\n[^1]: The |note.\n" "C-c C-k" '() '())))

(test "kill a footnote whose marker is alone on the line below, as markdown-mode"
  (check-equal? '("See.\n\n|" () "The note.\n" #f)
    (markdown-test/commands:run-unmarked "See.\n\n[^1]: The |note.\n[^1]\n" "C-c C-k" '() '())))

(test "kill a definition from the blank line after it, as markdown-mode"
  (check-equal? '("See [a][r] now.\n\n|\nAfter.\n" () "https://x.example" #f)
    (markdown-test/commands:run "See [a][r] now.\n\n[r]: https://x.example\n|\nAfter.\n" "C-c C-k" '() '())))

(test "a [ in code inside a reference's text starts no bracket: C-c C-k kills the reference, as markdown-mode"
  (check-equal? '("- Keep | here.\n" () "open `[` bracket" #f)
    (markdown-test/commands:run "- Keep [op|en `[` bracket][missing] here.\n" "C-c C-k" '() '())))

(test "a [ left open earlier, paragraphs before a reference, does not reach it: C-c C-k kills the reference alone"
  (check-equal? '("First [unfinished\n\nKeep me.\n\nSee | here.\n" () "word" #f)
    (markdown-test/commands:run "First [unfinished\n\nKeep me.\n\nSee [wo|rd][missing] here.\n" "C-c C-k" '() '())))
