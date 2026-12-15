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
    "(Array.from(v.querySelectorAll(':scope > .view-spacer'), (s) => Number(s.dataset.tunaCount)).reduce((a, n) => a + n, 0)"
    " + Array.from(v.querySelectorAll('[data-tuna-row]')).filter((r) => r.closest('.view') === v).length)"))

(define rows-js
  (string-append
    total-js
    " * v.querySelector('.ui-list-row, .line[data-tuna-row]').getBoundingClientRect().height"))

(define (frames-js selector expected-js)
  (string-append
    "(async () => { const v = document.querySelector('" selector "');"
    " const expected = " expected-js ";"
    " const heights = new Set([v.shadowRoot.getElementById('scroller').scrollHeight]);"
    " const r = v.getBoundingClientRect();"
    " v.shadowRoot.getElementById('scroller').dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, pointerType: 'mouse', clientX: r.right - 2, clientY: r.top + 5 }));"
    " const range = v.shadowRoot.getElementById('scroller').scrollHeight - v.shadowRoot.getElementById('scroller').clientHeight;"
    " let on = true; const watch = () => { if (!on) return; heights.add(v.shadowRoot.getElementById('scroller').scrollHeight); requestAnimationFrame(watch); };"
    " requestAnimationFrame(watch);"
    " const view = Number(v.dataset.view);"
    " for (let i = 1; i <= 10; i++) { v.shadowRoot.getElementById('scroller').scrollTop = Math.round(range * i / 10); await window.__settled(view); }"
    " const released = v.shadowRoot.getElementById('scroller').scrollTop;"
    " window.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, pointerType: 'mouse' }));"
    " await window.__settled(view); on = false; heights.add(v.shadowRoot.getElementById('scroller').scrollHeight);"
    " return [expected, Array.from(heights), released, v.shadowRoot.getElementById('scroller').scrollTop]; })()"))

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

;; The scroll height of the first frame in which a view showing another
;; buffer is seen.
(define first-height-js
  (string-append
    "(() => { const old = document.querySelector('.layout-view.selected .view').dataset.showing; window.__firstHeight = null;"
    " const look = () => { const v = document.querySelector('.layout-view.selected .view');"
    "   const c = v && v.shadowRoot && v.shadowRoot.getElementById('content');"
    "   if (v && v.dataset.showing !== old && c && c.style.opacity === '') { window.__firstHeight = v.shadowRoot.getElementById('scroller').scrollHeight; return; }"
    "   requestAnimationFrame(look); };"
    " requestAnimationFrame(look); return true; })()"))

;; A thumb drawn down the whole range and back to the middle draws the
;; line's pieces all along it; what was at the view's top when the thumb
;; let go is where it was once the page rests.
(define (settled-js selector)
  (string-append
    "(async () => { const v = document.querySelector('" selector "');"
    " const r = v.getBoundingClientRect(); const view = Number(v.dataset.view);"
    " v.shadowRoot.getElementById('scroller').dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, pointerType: 'mouse', clientX: r.right - 2, clientY: r.top + 5 }));"
    " for (const share of [0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1, 0.5]) {"
    "   v.shadowRoot.getElementById('scroller').scrollTop = Math.round((v.shadowRoot.getElementById('scroller').scrollHeight - v.shadowRoot.getElementById('scroller').clientHeight) * share); await window.__settled(view); }"
    " const top = () => { const p = Array.from(v.querySelectorAll('[data-tuna-piece]')).find((e) => e.getClientRects()[0].bottom > r.top);"
    "   return [p.dataset.tunaPiece, p.getClientRects()[0].top - r.top]; };"
    " const held = top();"
    " window.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, pointerType: 'mouse' }));"
    " await window.__settled(view);"
    " return [v.shadowRoot.getElementById('scroller').scrollHeight, held, top()]; })()"))

;; A wrapped line's pieces flow as one paragraph, so the rows each takes
;; differ: the stand-ins' estimate of those not drawn is off by a share
;; until a hand has drawn them. At 1000 and 600 px wide it was off by
;; 0.7 and 0.4 per cent.
(define (first-share b)
  (evaluate first-height-js)
  (let* ([selector (show! b)]
         [first (begin (test-runner:wait-until (lambda () (evaluate "window.__firstHeight !== null"))) (evaluate "window.__firstHeight"))]
         [answer (vector->list (evaluate (settled-js selector)))]
         [held (vector->list (cadr answer))] [rested (vector->list (caddr answer))])
    (check-equal? (car held) (car rested))
    (check (< (abs (- (cadr held) (cadr rested))) 1))
    (/ (abs (- first (car answer))) (car answer))))

(define (wrapped-line)
  (buffers:make (buffers:free-name "one-line")
    (apply string-append (map (lambda (i) (vector-ref '#("alpha " "be " "gamma " "delta ") (mod (* i 7919) 4))) (iota 40000)))))

(test "a wrapped long line's first frame is within a fiftieth of its settled height, and nothing moves at rest"
  (check (< (first-share (wrapped-line)) 1/50)))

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
      " for (const v of document.querySelectorAll('.view')) { const c = v.shadowRoot?.getElementById('content'); if (!c) continue;"
      "   new MutationObserver(() => { if (c.style.opacity === '0') window.unseenSeen = true; })"
      "     .observe(c, { attributes: true, attributeFilter: ['style'] }); }"
      " return true; })()"))
  (let ([b (buffers:make (buffers:free-name "thin")
             (apply views-test/md:doc '() (map (lambda (i) (thin '() (format "row ~a" i))) (iota 3000))))])
    (let ([selector (show! b)])
      (test-runner:wait-until
        (lambda ()
          (evaluate
            (string-append
              "(() => { const v = document.querySelector('" selector "');"
              " const c = v.shadowRoot.getElementById('content');"
              " const lines = v.querySelector(':scope > .view-lines').getBoundingClientRect();"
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
          " return drawn <= v.shadowRoot.getElementById('scroller').clientHeight * (1 + 2 * Number(v.getAttribute('reach'))) + row; })()"))))
  (test-browser:press! page "C-g"))

(test "a view keeps views:drawn-screens view heights drawn beyond its edges, and once that covers its reach a screen that changes no size makes it ask nothing"
  (let* ([b (buffers:make (buffers:free-name "covered")
              (apply string-append (map (lambda (i) (format "line ~a of a file\n" i)) (iota 3000))))]
         [selector (show! b)])
    (views:place! (layout:selected-view) (document:line-start (buffers:document b) 1500) (views:edge start))
    (test-browser:wait-for-applied page)
    (test-runner:wait-until
      (lambda ()
        (evaluate
          (string-append
            "(() => { const v = document.querySelector('" selector "');"
            " const lines = v.querySelector(':scope > .view-lines').getBoundingClientRect();"
            " const r = v.getBoundingClientRect(); const reach = Number(v.getAttribute('reach')) * v.shadowRoot.getElementById('scroller').clientHeight;"
            " const row = v.querySelector('.line[data-tuna-row]').getBoundingClientRect().height;"
            " const above = r.top - lines.top, below = lines.bottom - r.bottom;"
            " return above >= reach / 2 && below >= reach / 2 && above <= reach + 3 * row && below <= reach + 3 * row; })()"))))
    (let ([sent (evaluate (format "window.__reportsSent(~a)" (views:id (layout:selected-view))))])
      (buffers:insert! b (document:line-start (buffers:document b) 2900) "x")
      (test-browser:wait-for-applied page)
      (evaluate (format "window.__settled(~a)" (views:id (layout:selected-view))))
      (check-equal? sent (evaluate (format "window.__reportsSent(~a)" (views:id (layout:selected-view))))))))
