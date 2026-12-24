#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (design-tokens) (faces) (views) (layout) (buffers)
        (markdown) (markdown-test source) (faces-test))

(define page (test-browser:open (page-options [width 900] [height 600] [color-scheme (color-scheme light)])))

(buffers:define-layer shadowed)

(define b (markdown-test/source:markdown-buffer "look.md" "# Title\n\nSome **bold** text.\n"))

(buffers:set-spans! (buffers:layer b shadowed) 0 4 (list (list 0 4 (list (cons 'face faces:shadow)))))

(layout:switch-to-buffer b)

(markdown-test/source:settled b)

(test-browser:wait-for-applied page)

(define (looks face)
  (test-browser:call
    (lambda ()
      (let ([e (car (page-query page (format "[data-face=\"~a\"]" face)))])
        (map (lambda (property) (element-style e property)) '("color" "font-weight" "font-style"))))))

;; markdown-mode's markdown-markup-face inherits shadow, slanted and
;; weighted normally.
(define (markers-look-as-shadow)
  (let ([markers (looks "markdown.markup")])
    (check-equal? (car (looks "shadow")) (car markers))
    (check-equal? '("400" "normal") (cdr markers))))

(test "Markdown's markers draw in shadow's colour, at regular weight and upright, in light and dark"
  (markers-look-as-shadow)
  (faces-test:color-scheme! page #t)
  (test-browser:wait-for-applied page)
  (markers-look-as-shadow)
  (faces-test:color-scheme! page #f))

(test "so they do under Modus"
  (faces-test:set-case! page #t "")
  (markers-look-as-shadow)
  (faces-test:color-scheme! page #t)
  (test-browser:wait-for-applied page)
  (markers-look-as-shadow))

(define kinds (markdown-test/source:markdown-buffer "kinds.md"
                "---\nk: v\n---\n# Title\n\n- a\n\n> q\n\n***\n\n| x |\n|---|\n\n[t][r] [^1]\n\n[r]: https://r.example\n[^1]: n\n\n<b>x</b>\n"))

(define (style face property)
  (test-browser:call (lambda () (element-style (car (page-query page (format "[data-face=\"~a\"]" face))) property))))

(test "each kind of marker looks as markdown.markup does; a heading's # takes the heading's size, under Modus too; an address the string face's colour, not underlined"
  (faces-test:color-scheme! page #f)
  (layout:switch-to-buffer kinds)
  (markdown-test/source:settled kinds)
  (test-browser:wait-for-applied page)
  (for-each
    (lambda (kind) (check-equal? (cons kind (looks "markdown.markup")) (cons kind (looks kind))))
    '("markdown.markup.heading" "markdown.markup.list" "markdown.markup.quote" "markdown.markup.rule" "markdown.markup.table"
      "markdown.markup.reference" "markdown.markup.footnote" "markdown.markup.tag"))
  (faces-test:set-case! page #t ":root { --faces-markup-heading-1-font-size: 1.3em; }")
  (check (not (equal? (style "markup.heading.1" "font-size") (style "markdown.markup.list" "font-size"))))
  (check-equal? (style "markup.heading.1" "font-size") (style "markdown.markup.heading" "font-size"))
  (check-equal? (style "string" "color") (style "markup.link.url" "color"))
  (check-equal? "none" (style "markup.link.url" "text-decoration-line"))
  (layout:switch-to-buffer b))
