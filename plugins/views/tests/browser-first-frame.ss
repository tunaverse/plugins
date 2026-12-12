(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (haml) (views) (layout) (buffers) (document) (options) (ui) (views-test md)
        (minibuffer) (completion) (completion-list) (command-picker) (views-test settled))

(define page (test-browser:open (page-options [width 1000] [height 700])))

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(evaluate views-test/settled:install-js)

;; The view's rows: those drawn and those its own stand-ins stand for.
(define total-js
  (string-append
    "(Array.from(v.querySelectorAll(':scope > .view-content > .view-spacer'), (s) => Number(s.dataset.tunaCount)).reduce((a, n) => a + n, 0)"
    " + Array.from(v.querySelectorAll('[data-tuna-row]')).filter((r) => r.closest('.view') === v).length)"))

(define rows-js
  (string-append
    total-js
    " * v.querySelector('.ui-list-row, .line[data-tuna-row]').getBoundingClientRect().height"))

(define (frames-js selector expected-js)
  (string-append
    "(async () => { const v = document.querySelector('" selector "');"
    " const expected = " expected-js ";"
    " const heights = new Set([v.scrollHeight]);"
    " const r = v.getBoundingClientRect();"
    " v.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, pointerType: 'mouse', clientX: r.right - 2, clientY: r.top + 5 }));"
    " const range = v.scrollHeight - v.clientHeight;"
    " let on = true; const watch = () => { if (!on) return; heights.add(v.scrollHeight); requestAnimationFrame(watch); };"
    " requestAnimationFrame(watch);"
    " const view = Number(v.dataset.view);"
    " for (let i = 1; i <= 10; i++) { v.scrollTop = Math.round(range * i / 10); await window.__settled(view); }"
    " const released = v.scrollTop;"
    " window.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, pointerType: 'mouse' }));"
    " await window.__settled(view); on = false; heights.add(v.scrollHeight);"
    " return [expected, Array.from(heights), released, v.scrollTop]; })()"))

(define check-exact
  (case-lambda
    [(selector) (check-exact selector rows-js)]
    [(selector expected-js)
     (let ([answer (vector->list (evaluate (frames-js selector expected-js)))])
       (check-equal? (list (car answer)) (vector->list (cadr answer)))
       (check-equal? (caddr answer) (cadddr answer)))]))

(define (show! b)
  (layout:switch-to-buffer b)
  (test-browser:wait-for-applied page)
  (format ".layout-view.selected #view-~a" (views:id (layout:selected-view))))

(test "a file whose lines do not wrap is its true height from the first frame, and nothing moves at rest"
  (let ([b (buffers:make (buffers:free-name "plain")
             (apply string-append (map (lambda (i) (format "line ~a of a file\n" i)) (iota 3000))))])
    (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
    (check-exact (show! b))))

(test "a wrapped long line is as tall as its pieces from the first frame, those not drawn in stand-ins, and nothing moves at rest"
  (let ([b (buffers:make (buffers:free-name "one-line") (make-string (* 512 300) #\x))])
    (check-exact (show! b)
      (string-append
        "(v.querySelectorAll('.line[data-segment]').length"
        " + Array.from(v.querySelectorAll(':scope > .view-content > [data-pieces]'), (s) => Number(s.dataset.pieces)).reduce((a, n) => a + n, 0))"
        " * v.querySelector('.line[data-segment]').getBoundingClientRect().height"))))

(test "a list of rows is its true height from the first frame, and nothing moves at rest"
  (let ([b (buffers:make (buffers:free-name "rows") (ui:list '()))])
    (ui:set-rows! b (document:token (buffers:document b) 0) 5000
                  (lambda (i) (ui:label (number->string i))) (lambda (i) #f))
    (check-exact (show! b))))

(test "M-x's list is its true height from the first frame, and nothing moves at rest"
  (test-browser:press! page "M-x")
  (test-browser:wait-for-applied page)
  (check-exact ".view .view:has(.completion-row)")
  (test-browser:press! page "C-g"))

(define (thin-row node view) (haml (:div ([style "block-size: 2px; overflow: hidden"]) (views:draw-children view node))))

(buffers:define-kind thin (whole) (draw thin-row))

;; Rows 2 px tall: the first guess covers a fraction of the view, so the
;; page keeps the view unseen and asks for what covers it.
(test "a new view the first guess does not cover is unseen until what is drawn covers it"
  (evaluate
    (string-append
      "(() => { window.unseenSeen = false;"
      " new MutationObserver(() => { for (const c of document.querySelectorAll('.view-content'))"
      "   if (c.style.opacity === '0') window.unseenSeen = true; })"
      "   .observe(document.body, { subtree: true, attributes: true, attributeFilter: ['style'] });"
      " return true; })()"))
  (let ([b (buffers:make (buffers:free-name "thin")
             (apply views-test/md:doc '() (map (lambda (i) (thin '() (format "row ~a" i))) (iota 3000))))])
    (let ([selector (show! b)])
      (test-runner:wait-until
        (lambda ()
          (evaluate
            (string-append
              "(() => { const v = document.querySelector('" selector "');"
              " const c = v.querySelector(':scope > .view-content');"
              " const lines = c.querySelector(':scope > .view-lines').getBoundingClientRect();"
              " const r = v.getBoundingClientRect();"
              " return c.style.opacity === '' && lines.bottom >= r.bottom - 1; })()"))))
      (check-equal? #t (evaluate "window.unseenSeen")))))

;; The first guess draws more of a list than its reach; the page asks for
;; its reach, so every later screen carries no more than Tuna keeps.
(test "M-x's list, once measured, is drawn to no more than twice the page's reach beyond the view"
  (test-browser:press! page "M-x")
  (test-runner:wait-until
    (lambda ()
      (evaluate
        (string-append
          "(() => { const v = document.querySelector('.view .view:has(.completion-row)');"
          " if (!v) return false;"
          " const row = v.querySelector('.ui-list-row').getBoundingClientRect().height;"
          " const drawn = v.querySelectorAll('.ui-list-row').length * row;"
          " return drawn <= v.clientHeight * (1 + 2 * Number(v.querySelector('tuna-scroller').getAttribute('reach'))) + row; })()"))))
  (test-browser:press! page "C-g"))

(test "a view keeps views:drawn-screens view heights drawn beyond its edges, and once that covers its reach a screen that changes no size makes it ask nothing"
  (let* ([b (buffers:make (buffers:free-name "covered")
              (apply string-append (map (lambda (i) (format "line ~a of a file\n" i)) (iota 3000))))]
         [selector (show! b)])
    (views:scroll-to! (layout:selected-view) (document:line-start (buffers:document b) 1500) (views:align top))
    (test-browser:wait-for-applied page)
    (test-runner:wait-until
      (lambda ()
        (evaluate
          (string-append
            "(() => { const v = document.querySelector('" selector "');"
            " const lines = v.querySelector(':scope > .view-content > .view-lines').getBoundingClientRect();"
            " const r = v.getBoundingClientRect(); const reach = Number(v.querySelector('tuna-scroller').getAttribute('reach')) * v.clientHeight;"
            " const row = v.querySelector('.line[data-tuna-row]').getBoundingClientRect().height;"
            " const above = r.top - lines.top, below = lines.bottom - r.bottom;"
            " return above >= reach / 2 && below >= reach / 2 && above <= reach + 3 * row && below <= reach + 3 * row; })()"))))
    (let ([sent (evaluate (format "window.__reportsSent(~a)" (views:id (layout:selected-view))))])
      (buffers:insert! b (document:line-start (buffers:document b) 2900) "x")
      (test-browser:wait-for-applied page)
      (evaluate (format "window.__settled(~a)" (views:id (layout:selected-view))))
      (check-equal? sent (evaluate (format "window.__reportsSent(~a)" (views:id (layout:selected-view))))))))
