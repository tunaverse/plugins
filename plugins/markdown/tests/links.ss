#!tuna
(import (tuna) (test) (markdown) (markdown-test commands))

(test "link on a text region, as markdown-mode"
  (check-equal? '("See [here](https://x.example)| now.\n" ("" "here" "") none #f)
    (markdown-test/commands:run "See ^here| now.\n" "C-c C-l" '("https://x.example" keep "") '())))

(test "link on a URL region, as markdown-mode"
  (check-equal? '("See [Site](https://x.example \"A title\")| now.\n" ("https://x.example" "" "") none #f)
    (markdown-test/commands:run "See ^https://x.example| now.\n" "C-c C-l" '(keep "Site" "A title") '())))

(test "link at a blank place, as markdown-mode"
  (check-equal? '("See [Site](https://x.example)| now.\n" ("" "" "") none #f)
    (markdown-test/commands:run "See | now.\n" "C-c C-l" '("https://x.example" "Site" "") '())))

(test "plain URL, as markdown-mode"
  (check-equal? '("See <https://x.example>| now.\n" ("" "") none #f)
    (markdown-test/commands:run "See | now.\n" "C-c C-l" '("https://x.example" "") '())))

(test "link with no tooltip prompt, as markdown-mode"
  (check-equal? '("See [Site](https://x.example)| now.\n" ("" "") none #f)
    (markdown-test/commands:run "See | now.\n" "C-c C-l" '("https://x.example" "Site") (list (cons markdown:disable-tooltip-prompt #t)))))

(test "reference link undefined, as markdown-mode"
  (check-equal? '("# A\n\nSee [Site][r]| now.\n\n[r]: https://x.example\n\n# B\n" ("" "" "" "") none #f)
    (markdown-test/commands:run "# A\n\nSee | now.\n\n# B\n" "C-c C-l" '("[r]" "Site" "https://x.example" "") '())))

(test "reference link defined, as markdown-mode"
  (check-equal? '("See [Site][r]| now.\n\n[r]: https://x.example\n" ("" "") none #f)
    (markdown-test/commands:run "See | now.\n\n[r]: https://x.example\n" "C-c C-l" '("[r]" "Site") '())))

(test "implicit reference link, as markdown-mode"
  (check-equal? '("# A\n\nSee [Site][]| now.\n\n[Site]: https://x.example\n" ("" "" "" "") none #f)
    (markdown-test/commands:run "# A\n\nSee | now.\n" "C-c C-l" '("" "Site" "https://x.example" "") '())))

(test "image, as markdown-mode"
  (check-equal? '("See ![Alt](https://x.example/a.png)| now.\n" ("" "" "") none #f)
    (markdown-test/commands:run "See | now.\n" "C-c C-i" '("https://x.example/a.png" "Alt" "") '())))

(test "image on a region, as markdown-mode"
  (check-equal? '("See ![a cat](https://x.example/a.png)| now.\n" ("" "a cat" "") none #f)
    (markdown-test/commands:run "See ^a cat| now.\n" "C-c C-i" '("https://x.example/a.png" keep "") '())))

(test "reference link defined after indented code, as markdown-mode"
  (check-equal? '("    code\n[r]: https://x.example\n\nSee [Site][r]|.\n" ("" "") none #f)
    (markdown-test/commands:run "    code\n[r]: https://x.example\n\nSee |.\n" "C-c C-l" '("[r]" "Site") '())))

(test "edit an inline link with a title, every answer kept, as markdown-mode"
  (check-equal? '("See [a b](https://x.example \"T\")| now.\n" ("https://x.example" "a b" "T") none #f)
    (markdown-test/commands:run "See [a b](https://x.example \"T\")| now.\n" "C-c C-l" '(keep keep keep) '())))

(test "edit an inline link from the middle of its text, as markdown-mode"
  (check-equal? '("See [c](https://y.example)| now.\n" ("https://x.example" "a b" "T") none #f)
    (markdown-test/commands:run "See [a |b](https://x.example \"T\") now.\n" "C-c C-l" '("https://y.example" "c" "") '())))

(test "edit an inline link from its start, as markdown-mode"
  (check-equal? '("See [a b](https://x.example)| now.\n" ("https://x.example" "a b" "") none #f)
    (markdown-test/commands:run "See |[a b](https://x.example) now.\n" "C-c C-l" '(keep keep keep) '())))

(test "edit an inline link from its address, as markdown-mode"
  (check-equal? '("See [c](https://x.example)| now.\n" ("https://x.example" "a b" "") none #f)
    (markdown-test/commands:run "See [a b](https://x.ex|ample) now.\n" "C-c C-l" '(keep "c" keep) '())))

(test "an image under C-c C-l becomes a link, as markdown-mode"
  (check-equal? '("See [a](p.png)| now.\n" ("p.png" "a" "") none #f)
    (markdown-test/commands:run "See ![a|](p.png) now.\n" "C-c C-l" '(keep keep keep) '())))

(test "a link under C-c C-i becomes an image, as markdown-mode"
  (check-equal? '("See ![a](p.png)| now.\n" ("p.png" "a" "") none #f)
    (markdown-test/commands:run "See [a|](p.png) now.\n" "C-c C-i" '(keep keep keep) '())))

(test "edit an image with a title, as markdown-mode"
  (check-equal? '("See ![b](p.png \"T\")| now.\n" ("p.png" "a" "T") none #f)
    (markdown-test/commands:run "See ![a|](p.png \"T\") now.\n" "C-c C-i" '(keep "b" keep) '())))

(test "edit a defined full reference, as markdown-mode"
  (check-equal? '("See [a][r]| now.\n\n[r]: https://x.example\n" ("[r]" "a") none #f)
    (markdown-test/commands:run "See [a|][r] now.\n\n[r]: https://x.example\n" "C-c C-l" '(keep keep) '())))

(test "edit an undefined full reference, as markdown-mode"
  (check-equal? '("# A\n\nSee [a][r]| now.\n\n[r]: https://x.example\n\n# B\n" ("[r]" "a" "" "") none #f)
    (markdown-test/commands:run "# A\n\nSee [a|][r] now.\n\n# B\n" "C-c C-l" '(keep keep "https://x.example" "") '())))

(test "edit a collapsed reference, as markdown-mode"
  (check-equal? '("See [a][]| now.\n\n[a]: https://x.example\n" ("[]" "a") none #f)
    (markdown-test/commands:run "See [a|][] now.\n\n[a]: https://x.example\n" "C-c C-l" '(keep keep) '())))

(test "a full reference made inline, as markdown-mode"
  (check-equal? '("See [a](https://y.example)| now.\n\n[r]: https://x.example\n" ("[r]" "a" "") none #f)
    (markdown-test/commands:run "See [a|][r] now.\n\n[r]: https://x.example\n" "C-c C-l" '("https://y.example" keep "") '())))

(test "edit an angle autolink, as markdown-mode"
  (check-equal? '("See [Site](https://x.example)| now.\n" ("https://x.example" "" "") none #f)
    (markdown-test/commands:run "See <https://x.exa|mple> now.\n" "C-c C-l" '(keep "Site" "") '())))

(test "edit a bare URL, as markdown-mode"
  (check-equal? '("See [Site](https://x.example)| now.\n" ("https://x.example" "" "") none #f)
    (markdown-test/commands:run "See https://x.exa|mple now.\n" "C-c C-l" '(keep "Site" "") '())))

(test "edit a link with a single-quoted title, as markdown-mode"
  (check-equal? '("See [a](u \"T\")| now.\n" ("u" "a" "T") none #f)
    (markdown-test/commands:run "See [a](u 'T'|) now.\n" "C-c C-l" '(keep keep keep) '())))

(test "next link, as markdown-mode"
  (check-equal? '("A |[a](u) b <https://x.example> c [d][r] e.\n" () none #f)
    (markdown-test/commands:run "|A [a](u) b <https://x.example> c [d][r] e.\n" "M-n" '() '())))

(test "next link twice, as markdown-mode"
  (check-equal? '("A [a](u) b |<https://x.example> c [d][r] e.\n" () none #f)
    (markdown-test/commands:run "|A [a](u) b <https://x.example> c [d][r] e.\n" "M-n M-n" '() '())))

(test "next link past the last, as markdown-mode"
  (check-equal? '("A [a](u) b <https://x.example> c |[d][r] e.\n" () none #f)
    (markdown-test/commands:run "|A [a](u) b <https://x.example> c [d][r] e.\n" "M-n M-n M-n M-n" '() '())))

(test "next link from inside a link, as markdown-mode"
  (check-equal? '("A [a](u) b |[c](v).\n" () none #f)
    (markdown-test/commands:run "A [a|](u) b [c](v).\n" "M-n" '() '())))

(test "next link skips a bare URL and a shortcut reference, as markdown-mode"
  (check-equal? '("A https://x.example b [s] c |[d](u).\n\n[s]: v\n" () none #f)
    (markdown-test/commands:run "|A https://x.example b [s] c [d](u).\n\n[s]: v\n" "M-n" '() '())))

(test "next link skips an email autolink, as markdown-mode"
  (check-equal? '("A <a@b.example> b |[c](u).\n" () none #f)
    (markdown-test/commands:run "|A <a@b.example> b [c](u).\n" "M-n" '() '())))

(test "next link to an image, as markdown-mode"
  (check-equal? '("A |![a](u) b.\n" () none #f)
    (markdown-test/commands:run "|A ![a](u) b.\n" "M-n" '() '())))

(test "next link to a wiki link, as markdown-mode"
  (check-equal? '("A |[[w]] b.\n" () none #f)
    (markdown-test/commands:run "|A [[w]] b.\n" "M-n" '() (list (cons markdown:dialect (cons 'wiki-links (markdown:dialect)))))))

(test "next link skips a footnote marker, as markdown-mode"
  (check-equal? '("A [^1] b |[c](u).\n\n[^1]: x\n" () none #f)
    (markdown-test/commands:run-unmarked "|A [^1] b [c](u).\n\n[^1]: x\n" "M-n" '() '())))

(test "previous link, as markdown-mode"
  (check-equal? '("A [a](u) b |[c](v).\n" () none #f)
    (markdown-test/commands:run "A [a](u) b [c](v)|.\n" "M-p" '() '())))

(test "previous link from inside a link, as markdown-mode"
  (check-equal? '("A |[a](u) b [c](v).\n" () none #f)
    (markdown-test/commands:run "A [a](u) b [c|](v).\n" "M-p" '() '())))

(test "previous link over a linked image, as markdown-mode"
  (check-equal? '("See |[![b](i.png)](u) now.\n" () none #f)
    (markdown-test/commands:run "See [![b](i.png)](u)| now.\n" "M-p" '() '())))

(test "no next link, as markdown-mode"
  (check-equal? '("A [a](u)| b.\n" () none #f)
    (markdown-test/commands:run "A [a](u)| b.\n" "M-n" '() '())))

(test "no previous link, as markdown-mode"
  (check-equal? '("A |[a](u) b.\n" () none #f)
    (markdown-test/commands:run "A |[a](u) b.\n" "M-p" '() '())))

(test "wiki link on a word, as markdown-mode"
  (check-equal? '("See [[wo|rd]] now.\n" () none #f)
    (markdown-test/commands:run "See wo|rd now.\n" "C-c C-s w" '() '())))

(test "wiki link on a region, as markdown-mode"
  (check-equal? '("See [[two words|]] now.\n" () none #f)
    (markdown-test/commands:run "See ^two words| now.\n" "C-c C-s w" '() '())))

(test "wiki link removed, as markdown-mode"
  (check-equal? '("See Pa|ge now.\n" () none #f)
    (markdown-test/commands:run "See [[Pa|ge]] now.\n" "C-c C-s w" '() '())))

(test "empty wiki link, as markdown-mode"
  (check-equal? '("A\n\n[[|]]\n" () none #f)
    (markdown-test/commands:run "A\n\n|\n" "C-c C-s w" '() '())))

(test "link on a footnote definition's label, as markdown-mode"
  (check-equal? '("See [^1] now.\n\n[^1[c](https://x.example)|]: x\n" ("" "" "") none #f)
    (markdown-test/commands:run-unmarked "See [^1] now.\n\n[^1|]: x\n" "C-c C-l" '("https://x.example" "c" "") '())))
