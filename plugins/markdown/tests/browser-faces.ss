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
