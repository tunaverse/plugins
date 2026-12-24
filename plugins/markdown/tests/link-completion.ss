#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (ask) (modes) (views) (layout) (markdown) (markdown-test commands)
        (markdown-test source))

;; The prompts are recorded as markdown-mode's completing-read and
;; read-string calls were for the expected lists, so the two compare
;; whole. A footnote's ^ would mark a region in
;; markdown-test/commands:show!, so the text is shown here.
(define (prompts text keys answers)
  (let ([asked '()] [remaining answers])
    (define (answer! question offered initial)
      (set! asked (cons (list question offered initial) asked))
      (let ([a (car remaining)])
        (set! remaining (cdr remaining))
        (if (eq? a 'keep) (or initial "") a)))
    (options:set! ask:line-with-candidates-reader
      (case-lambda
        [(question candidates default) (assertion-violation 'prompts "asked without the text to start from" question)]
        [(question candidates default initial history) (answer! question candidates initial)]))
    (options:set! ask:line-with-history-reader (lambda (question initial history) (answer! question 'line initial)))
    (test-user:show! text #\|)
    (let ([b (views:buffer (layout:selected-view))])
      (modes:set-major-mode markdown:mode b)
      (markdown-test/source:settled b))
    (test-user:settle)
    (test-user:press! keys)
    (test-runner:wait-until (lambda () (null? remaining)))
    (test-user:settle)
    (options:unset! ask:line-with-candidates-reader ask:line-with-history-reader)
    (list (reverse asked) (test-user:text))))

(test "C-c C-l offers the defined references, then the addresses the buffer uses in their order, as markdown-mode"
  (check-equal?
    '((("URL or [reference]: "
        ("[ref]" "[two]" "https://a.example" "https://b.example" "https://c.example" "c@d.example" "https://d.example"
         "https://e.example" "https://f.example")
        #f)
       ("Link text: " ("ref" "two") #f))
      "[Site][ref]|See [a](https://a.example) and <https://b.example> and https://c.example and <c@d.example> and [x][Ref].\n\n[Ref]: https://d.example\n[Two]: https://e.example\n\nLast [f](https://f.example).\n")
    (prompts "|See [a](https://a.example) and <https://b.example> and https://c.example and <c@d.example> and [x][Ref].\n\n[Ref]: https://d.example\n[Two]: https://e.example\n\nLast [f](https://f.example).\n"
             "C-c C-l" '("[ref]" "Site"))))

(test "C-c C-l on a link starts from its address and text, offering the link's own address too, as markdown-mode"
  (check-equal?
    '((("URL or [reference]: " ("[ref]" "https://a.example" "https://d.example") "https://a.example")
       ("Link text (blank for plain URL): " ("ref") "a")
       ("Title (tooltip text, optional): " line #f))
      "See [a](https://a.example)| here.\n\n[Ref]: https://d.example\n")
    (prompts "See [a|](https://a.example) here.\n\n[Ref]: https://d.example\n" "C-c C-l" '(keep keep keep))))

(test "C-c C-l with an undefined reference offers the used addresses for its definition, as markdown-mode"
  (check-equal?
    '((("URL or [reference]: " ("[ref]" "https://d.example") #f)
       ("Link text: " ("ref") #f)
       ("Reference URL: " ("https://d.example") #f)
       ("Title (tooltip text, optional): " line #f))
      "See [Site][new]|it.\n\n[Ref]: https://d.example\n\n[new]: https://d.example\n")
    (prompts "See |it.\n\n[Ref]: https://d.example\n" "C-c C-l" '("[new]" "Site" "https://d.example" ""))))

(test "C-c C-i offers what C-c C-l offers, as markdown-mode"
  (check-equal?
    '((("URL or [reference]: " ("[ref]" "https://a.example" "https://d.example") #f)
       ("Alt text: " ("ref") #f)
       ("Title (tooltip text, optional): " line #f))
      "![Alt](https://a.example)|See [a](https://a.example) here.\n\n[Ref]: https://d.example\n")
    (prompts "|See [a](https://a.example) here.\n\n[Ref]: https://d.example\n" "C-c C-i" '("https://a.example" "Alt" ""))))

(test "C-c C-l offers what the parse reads, where markdown-mode offers a definition in a code block, a footnote's label and an address in inline code, and leaves out a bracketed destination"
  (check-equal?
    '(("URL or [reference]: " ("[two]" "img.png" "https://n.example" "<other.md>") #f)
      ("Link text (blank for plain URL): " ("two") #f)
      ("Title (tooltip text, optional): " line #f))
    (car (prompts "|See `https://code.example` and ![i](img.png)[^1].\n\n```\n[Code]: https://code2.example\n```\n\n[^1]: A note https://n.example\n[Two]: <other.md>\n"
                  "C-c C-l" '("x" "y" "")))))

(test "keeping a link's address at the prompt keeps it, though a longer address the buffer uses matches it"
  (check-equal? '("See [a](https://x.example)| and [b](https://x.example/long).\n" ("https://x.example" "a" "") none #f)
    (markdown-test/commands:run "See [a|](https://x.example) and [b](https://x.example/long).\n" "C-c C-l" '(keep keep keep) '())))

(test "C-c C-l offers a definition's address without its title, in any of CommonMark's three forms, as markdown-mode, and a bracketed address as written"
  (check-equal?
    '("URL or [reference]: "
      ("[r]" "[s]" "[v]" "[w]" "[c]" "[b]" "https://a.example" "https://d.example" "https://s.example" "https://v.example"
       "<w x.md>" "https://e.example")
      #f)
    (caar (prompts "|See [a](https://a.example).\n\n[R]: https://d.example 'T'\n[S]: https://s.example (T)\n[V]: https://v.example \"T\"\n[W]: <w x.md> 'T'\n[c]:\n[d]: https://e.example\n[b]: <\n"
                   "C-c C-l" '("x" "y" "")))))
