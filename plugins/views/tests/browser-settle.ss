(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (document) (options) (ui)
        (views-test settled))

(define page (test-browser:open (page-options [width 1000] [height 600] [color-scheme (color-scheme light)])))

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(evaluate views-test/settled:install-js)

(define (show! b)
  (layout:switch-to-buffer b)
  (test-browser:wait-for-applied page)
  (settled!))

(define (view) (layout:selected-view))

(define (settled!) (evaluate (format "window.__settled(~a)" (views:id (view)))))

(define (view-js expression)
  (evaluate (format "(() => { const view = document.getElementById('view-~a'); return ~a; })()" (views:id (view)) expression)))

;; The line at the top edge and how far its top lies from the edge.
(define (top-line)
  (vector->list
    (view-js (string-append
               "(() => { const top = view.getBoundingClientRect().top;"
               " const line = [...view.querySelectorAll('.line[data-tuna-at]')].find((l) => l.getBoundingClientRect().bottom > top + 1);"
               " return [line.dataset.tunaAt, line.getBoundingClientRect().top - top]; })()"))))

(define (view-box)
  (let ([selector (format "#view-~a" (views:id (view)))])
    (test-browser:call (lambda () (element-box (car (page-query page selector)))))))

(define (scroll-by! px)
  (let ([box (view-box)])
    (test-browser:call
      (lambda () (page-wheel! page (make-point (+ (rectangle-x box) 200) (+ (rectangle-y box) 100)) 0 px)))
    (settled!)))

(define (lines n) (apply string-append (map (lambda (i) (format "line ~a of the text\n" (+ i 1))) (iota n))))

(define (line-start b n) (document:line-start (buffers:document b) n))

(test "a fold made and opened under a scrolled view moves the line at its top edge under a pixel"
  (let ([b (buffers:make (buffers:free-name "folded") (lines 2000))])
    (show! b)
    (scroll-by! 20000)
    (let ([before (top-line)])
      (views:fold! (view) (line-start b 100) (line-start b 400))
      (test-browser:wait-for-applied page)
      (settled!)
      (let ([after (top-line)])
        (check-equal? (car before) (car after))
        (check (< (abs (- (cadr before) (cadr after))) 1)))
      (views:unfold! (view) (line-start b 200))
      (test-browser:wait-for-applied page)
      (settled!)
      (let ([after (top-line)])
        (check-equal? (car before) (car after))
        (check (< (abs (- (cadr before) (cadr after))) 1))))))

;; The scroller is settled when it has told its facts for the screen: its
;; asks attribute and its facts are watched from the page.
(define watch-js
  (string-append
    "(() => { const s = () => document.getElementById('view-" "~a" "');"
    " window.__screens = 0; document.addEventListener('datastar-fetch', (e) => {"
    "   if (e.detail?.type === 'datastar-patch-elements') window.__screens += 1; });"
    " return true; })()"))

(test "an ask that draws nothing new is still answered by a screen"
  (let ([b (buffers:make (buffers:free-name "asked") (lines 3000))])
    (show! b)
    (evaluate (format watch-js (views:id (view))))
    (let ([asks (view-js "Number(view.getAttribute('asks'))")]
          [rows (view-js "view.querySelectorAll('[data-tuna-row]').length")])
      (view-js (string-append
                 "(() => { const drawn = [...view.querySelectorAll('[data-tuna-row]')].map((r) => Number(r.dataset.tunaRow));"
                 " view.dispatchEvent(new CustomEvent('tuna-facts', { detail: {"
                 " version: JSON.parse(view.getAttribute('edits')).version,"
                 " top: [0, 0], bottom: [5, 0], x: 0, left: [], placed: JSON.parse(view.getAttribute('place')).n,"
                 " ask: { rows: [drawn[0], drawn.at(-1) + 1] } } })); return true; })()"))
      (test-runner:wait-until (lambda () (> (view-js "Number(view.getAttribute('asks'))") asks)))
      (check-equal? rows (view-js "view.querySelectorAll('[data-tuna-row]').length")))))

(test "a screen that changes only one row's text makes the scroller settle, measuring the row anew"
  (let ([b (buffers:make (buffers:free-name "edited") (lines 3000))])
    (show! b)
    (let ([height (view-js "view.shadowRoot.getElementById('scroller').scrollHeight")] [before (top-line)])
      (buffers:insert! b (line-start b 5) (make-string 400 #\y))
      (test-browser:wait-for-applied page)
      (test-runner:wait-until (lambda () (> (view-js "view.shadowRoot.getElementById('scroller').scrollHeight") height)))
      (check-equal? before (top-line)))))

(test "switching wrapping on in a view scrolled sideways shows text at once, as wide as the view, and hides the view in no frame"
  (let ([b (buffers:make (buffers:free-name "wide")
             (apply string-append (map (lambda (i) (string-append (make-string 300 #\w) (format " ~a\n" i))) (iota 200))))])
    (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
    (show! b)
    (let ([box (view-box)])
      (test-browser:call
        (lambda () (page-wheel! page (make-point (+ (rectangle-x box) 200) (+ (rectangle-y box) 100)) 1500 0)))
      (settled!))
    (check (> (view-js "view.shadowRoot.getElementById('scroller').scrollLeft") 1000))
    (view-js (string-append
               "(() => { window.__hidden = 0; const c = () => view.shadowRoot.getElementById('content');"
               " const look = () => { if (c().style.opacity === '0') window.__hidden += 1; if (window.__looking) requestAnimationFrame(look); };"
               " window.__looking = true; requestAnimationFrame(look); return true; })()"))
    (buffers:with-buffer b (options:set-local! views:wrap-lines #t))
    (test-browser:wait-for-applied page)
    (settled!)
    (check-equal? (view-js "view.shadowRoot.getElementById('scroller').clientWidth") (view-js "view.shadowRoot.getElementById('scroller').scrollWidth"))
    (check-equal? 0 (view-js "view.shadowRoot.getElementById('scroller').scrollLeft"))
    (check (view-js "[...view.querySelectorAll('.line')].some((l) => { const r = l.getBoundingClientRect(), v = view.getBoundingClientRect(); return r.bottom > v.top && r.top < v.bottom && l.textContent.includes('www'); })"))
    (check-equal? 0 (view-js "(window.__looking = false, window.__hidden)"))))

(test "under a hand a list's rows keep their spacing: no scroll extent changes between frames from the press to the release"
  (let ([b (buffers:make (buffers:free-name "rows") (ui:list '()))])
    (ui:set-rows! b (document:token (buffers:document b) 0) 3000
                  (lambda (i) (ui:label (number->string i))) (lambda (i) #f))
    (show! b)
    (check-equal? '#()
      (view-js
        (string-append
          "(async () => { const r = view.getBoundingClientRect(); const id = Number(view.dataset.view);"
          " const read = () => [view.shadowRoot.getElementById('scroller').scrollHeight, view.shadowRoot.getElementById('scroller').scrollWidth].join(' '); const first = read(); const changed = [];"
          " let on = true; const frame = () => { if (!on) return; const now = read(); if (now !== first) changed.push(now); requestAnimationFrame(frame); };"
          " view.shadowRoot.getElementById('scroller').dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, pointerType: 'mouse', clientX: r.right - 2, clientY: r.top + 5 }));"
          " requestAnimationFrame(frame);"
          " const range = view.shadowRoot.getElementById('scroller').scrollHeight - view.shadowRoot.getElementById('scroller').clientHeight;"
          " for (const share of [0.1, 0.35, 0.6, 0.85, 0.5]) { view.shadowRoot.getElementById('scroller').scrollTop = Math.round(range * share); await window.__settled(id); }"
          " on = false; window.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, pointerType: 'mouse' }));"
          " await window.__settled(id); return changed; })()")))))
