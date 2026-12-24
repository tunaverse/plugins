#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (options) (layout) (views) (buffers) (document) (terminal)
        (design-tokens) (views-test box))

(define page (test-browser:open (page-options [width 800] [height 500])))

(views-test/box:install! page)

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(options:set! terminal:shell '("bash" "--norc" "--noprofile"))
(options:set! terminal:environment '(("PS1" . "$ ") ("HISTFILE" . #f)))

(define t (terminal:start #f))
(layout:switch-to-buffer t)

(define id (views:id (layout:selected-view)))

;; The caret the terminal's view paints: its width in tenths of one of
;; the screen's cells, its opacity, and whether it has a background, an
;; outline and a shadow.
(define (caret)
  (evaluate
    (format (string-append
              "(() => { const view = document.getElementById('view-~a'); const c = caretOf(view); if (c === null) return null;"
              " const walk = document.createTreeWalker(view.querySelector('.terminal-screen'), NodeFilter.SHOW_TEXT);"
              " let t = walk.nextNode(); while (t !== null && t.data.length === 0) t = walk.nextNode();"
              " const r = document.createRange(); r.setStart(t, 0); r.setEnd(t, 1); const cell = r.getBoundingClientRect().width;"
              " const s = getComputedStyle(c);"
              " return [Math.round(10 * c.getBoundingClientRect().width / cell), s.opacity, s.backgroundColor !== 'rgba(0, 0, 0, 0)',"
              "   s.outlineStyle !== 'none', s.boxShadow !== 'none', s.visibility]; })()")
            id)))

(define (shape! sequence style)
  (terminal:send! t (format "printf '\\e[~a q'\r" sequence))
  (test-runner:wait-until
    (lambda ()
      (test-browser:call (lambda () (pair? (page-query page (format "#view-~a .terminal-screen[data-cursor=\"~a\"]" id style)))))))
  (test-browser:wait-for-applied page)
  (caret))

(test "the view's caret takes the shape the program asks for: a block and an underline one cell wide, a hollow block outlined, a bar the width of any caret"
  (test-runner:wait-until
    (lambda () (evaluate (format "(document.querySelector('#view-~a .terminal-screen')?.textContent ?? '').includes('$')" id))))
  (check-equal? '#(10 "0.5" #t #f #f "visible") (shape! 2 "block"))
  (check-equal? '#(10 "1" #f #f #t "visible") (shape! 4 "underline"))
  (let ([bar (shape! 6 "bar")])
    (check (< (vector-ref bar 0) 4))
    (check-equal? '("1" #t #f #f "visible") (cdr (vector->list bar)))))
