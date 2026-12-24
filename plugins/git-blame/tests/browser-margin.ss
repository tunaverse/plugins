#!tuna
(import (tuna) (test) (test-user) (test-browser) (cdp page) (design-tokens) (inter) (views) (options) (buffers)
        (diff-gutter) (git-blame) (git-test repositories) (git-status-test) (git-file-test) (views-test box) (views-test settled) (views-test pixels))

(define repo (git-file-test:repository! "repo"))
(define lib (git-file-test:visit! "repo" "lib.py"))

(options:set! git-blame:read-only? #f)
(buffers:with-buffer lib (options:set-local! views:wrap-lines #f) (options:set-local! diff-gutter:mode #f))
(buffers:insert! lib 1 (string-append (make-string 200 #\x2588) "\n"))

(define page (test-browser:open (page-options [width 900] [height 500] [color-scheme (color-scheme light)])))

(views-test/box:install! page)
(define (evaluate js) (views-test/settled:evaluate page js))
(evaluate views-test/settled:install-js)

(define v (git-file-test:view))

(define (view-js expression)
  (evaluate (format "(() => { const view = document.getElementById('view-~a'); return ~a; })()" (views:id v) expression)))

(define (scroll-to! x)
  (view-js (format "(scrollBox(view).scrollLeft = ~a, true)" x))
  (views-test/settled:settle! page (views:id v)))

(define (measures)
  (vector->list (view-js "(() => { const s = scrollBox(view); const r = s.getBoundingClientRect(); return [r.left, r.top, r.left + parseFloat(getComputedStyle(s).paddingInlineStart), r.bottom, parseFloat(getComputedStyle(view.shadowRoot.getElementById('cell')).inlineSize)]; })()")))

(define (blame! style)
  (options:set! git-blame:styles (list style))
  (git-file-test:menu! "b"))

(test "a heading above its lines scrolls sideways with them and shows nothing left of the text"
  (blame! git-blame:headings-style)
  (scroll-to! 60)
  (check (< 1 (view-js "view.querySelectorAll('.git-blame-heading').length")))
  (let-values ([(left top text bottom ch) (apply values (measures))])
    (check-equal? 8 (- text left))
    (views-test/pixels:take! page)
    (check-equal? '((255 255 255)) (views-test/pixels:colours page left top text (- bottom 2))))
  (git-file-test:press! "C-c C-q"))

(test "the margin is 42 of the view's characters wide, whatever its own font, and stays beside the text with a gap that is bare"
  (blame! git-blame:margin-style)
  (scroll-to! 60)
  (let-values ([(left top text bottom ch) (apply values (measures))])
    (check (< (abs (- (* 44 ch) (- text left 8))) 0.5))
    (check (< (abs (- (* 42 ch) (view-js "view.querySelector('[data-gutter=\"git-blame\"]').getBoundingClientRect().width"))) 0.5))
    (check (< (abs (- left -8 (view-js "view.querySelector('[data-gutter=\"git-blame\"]').getBoundingClientRect().left"))) 0.5))
    (views-test/pixels:take! page)
    (check-equal? '((255 255 255)) (views-test/pixels:colours page (- text (* 2 ch)) top text (- bottom 2)))
    (check (< 5 (length (views-test/pixels:colours page left top (- text (* 2 ch)) bottom))))))
