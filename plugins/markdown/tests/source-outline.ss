(import (tuna) (test) (test-runner) (test-user) (options) (tables) (keys) (modes) (buffers) (document) (views) (layout)
        (editing) (ui) (syntax-highlighting) (outline) (outline-picker) (outline-list) (breadcrumb) (status-line) (markdown)
        (markdown-test source) (outline-picker-test reading) (status-line-test))

(options:set! outline:idle-delay 0.05)

(keys:bind! keys:global "C-c o s" outline-list:show)

(define markdown-buffer markdown-test/source:markdown-buffer)
(define settled markdown-test/source:settled)

(define text
  "# A\ntext\n## A1\n### A11\n## A2\n# B\n> # quoted\n\n#### deep\n\nSetext\n------\n\n#\n\n```\n# not a heading\n```\n")

;; A buffer's text starts one position in.
(define (entries o)
  (let ([found '()])
    (outline:walk o
      (lambda (e ancestors)
        (set! found (cons (list (length ancestors) (outline:entry-name e) (outline:entry-kind e)
                                (- (outline:entry-start e) 1) (- (outline:entry-end e) 1) (- (outline:entry-point e) 1))
                          found))))
    (reverse found)))

(define b (markdown-buffer "outline.md" text))

;; markdown-mode's nested imenu index of the text is A (A1 (A11) A2) and
;; B (deep Setext), with deep under two - entries for the levels it
;; skips and . entries for A, A1 and B themselves; an entry here is both
;; a place and a parent, so it needs neither.
(test "each heading outside a quote or an item is an entry, its range its whole section, nested by level, its point at its # or text"
  (check-equal? `((0 "A" heading 0 29 0) (1 "A1" heading 9 23 9) (2 "A11" heading 15 23 15) (1 "A2" heading 23 29 23)
                  (0 "B" heading 29 71 29) (1 "deep" heading 45 56 45) (1 "Setext" heading 56 71 56)
                  (0 "-" heading 71 ,(string-length text) 71))
                (entries (outline:get b))))

(test "a heading whose text is blank, as an entity for a space makes it, is named -"
  (check-equal? '("-") (map outline:entry-name (outline:roots (outline:get (markdown-buffer "blank.md" "# &#32;\n"))))))

(test "the outline is of the buffer as it is: a heading just typed is in it"
  (let ([c (markdown-buffer "typed.md" "# One\n")])
    (check-equal? '("One") (map outline:entry-name (outline:roots (outline:get c))))
    (buffers:replace! c 7 7 "# Two\n")
    (check-equal? '("One" "Two") (map outline:entry-name (outline:roots (outline:get c))))))

(test "the source answers #f for a buffer in another mode, and for a Markdown buffer with no highlighting job"
  (let ([plain (buffers:make (buffers:free-name "plain.md") "# H\n")])
    (check-equal? #f (markdown:outline-source plain)))
  (let ([highlighter (tables:ref syntax-highlighting:highlighters markdown:mode #f)])
    (tables:remove! syntax-highlighting:highlighters markdown:mode)
    (let ([c (markdown-buffer "nojob.md" "# H\n")])
      (check-equal? #f (markdown:outline-source c)))
    (tables:set! syntax-highlighting:highlighters markdown:mode highlighter)))

(test "the source answers #f for a buffer killed before its job answered"
  (let* ([c (markdown-buffer "killed.md" "# H\n")] [answer 'none]
         [t (spawn-task (lambda (restore) (set! answer (markdown:outline-source c))))])
    (buffers:kill! c)
    (test-runner:wait-until (lambda () (not (eq? answer 'none))))
    (check-equal? #f answer)))

(test "M-g i offers the headings by their paths"
  (outline-picker-test/reading:go! b 1 0)
  (test-user:press! "M-g i")
  (check-equal? '(("Headings" "A") ("Headings" "A/A1") ("Headings" "A/A1/A11") ("Headings" "A/A2") ("Headings" "B")
                  ("Headings" "B/deep") ("Headings" "B/Setext") ("Headings" "-"))
                (outline-picker-test/reading:rows))
  (outline-picker-test/reading:quit!))

(tables:set! status-line:segments breadcrumb:path (status-line:left 40))

(test "the breadcrumb shows the sections around point"
  (outline-picker-test/reading:go! b 4 1)
  (test-user:press! "C-l")
  (test-runner:wait-until (lambda () (equal? "A > A1 > A11" (status-line-test:segment-text (layout:selected-view) breadcrumb:path)))))

(test "outline-list lists the headings as nested sections"
  (outline-picker-test/reading:go! b 1 0)
  (test-user:press! "C-c o s")
  (test-runner:wait-until (lambda () (buffers:find "*Outline outline.md*")))
  (let ([list-buffer (buffers:find "*Outline outline.md*")])
    (test-runner:wait-until (lambda () (ui:find-section list-buffer '((entry . "A/A1/A11") (entry . "A/A1") (entry . "A")))))
    (check (ui:find-section list-buffer '((entry . "B/deep") (entry . "B"))))))
