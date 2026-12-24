#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (tables) (web) (views) (layout) (layout-split) (buffers)
        (document) (editing) (web-test relay) (views-test settled) (views-test box))

;; Run before the page's own scripts: every tuna-facts event the page
;; raises is kept, so a test can ask later which of them was posted, and
;; every attribute and style that scroller.js writes is noted with the
;; element it was written on.
(define early
  (string-append
    web-test/relay:script
    ";(() => { window.__raised = []; window.__errors = []; window.__writes = [];"
    " document.addEventListener('tuna-facts', (e) => window.__raised.push(e), true);"
    " window.addEventListener('error', (e) => window.__errors.push(String(e.message)));"
    " const mine = () => new Error().stack.includes('scroller.js');"
    " const note = (el, what) => { if (el instanceof Element && mine()) window.__writes.push([el, what]); };"
    " for (const name of ['setAttribute', 'removeAttribute', 'toggleAttribute']) {"
    "   const plain = Element.prototype[name];"
    "   Element.prototype[name] = function (...args) { note(this, name + ' ' + args[0]); return plain.apply(this, args); }; }"
    " const owner = new WeakMap(); const style = Object.getOwnPropertyDescriptor(HTMLElement.prototype, 'style');"
    " Object.defineProperty(HTMLElement.prototype, 'style', { ...style, get() { const s = style.get.call(this); owner.set(s, this); return s; } });"
    " for (const name of ['setProperty', 'removeProperty']) {"
    "   const plain = CSSStyleDeclaration.prototype[name];"
    "   CSSStyleDeclaration.prototype[name] = function (...args) { note(owner.get(this), 'style ' + args[0]); return plain.apply(this, args); }; }"
    " })();"))

(define (lines name n) (apply string-append (map (lambda (i) (format "~a ~a\n" name (+ i 1))) (iota n))))

(define b (buffers:make (buffers:free-name "long") (lines "line" 500)))

;; Shown before the page opens, so the page's own HTML holds the view.
(layout:switch-to-buffer b)

(define page (test-browser:open (page-options [width 1000] [height 700]) early))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define (settle! v) (views-test/settled:settle! page (views:id v)))

(define (mouse! type x y . more)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchMouseEvent"
        (append (list (cons "type" type) (cons "x" (inexact x)) (cons "y" (inexact y))) more)))))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (posts) (evaluate "window.__relay.log.length"))

(define (reports-from from v)
  (filter (lambda (item) (and item (equal? "view" (field item "type")) (eqv? (views:id v) (field item "id"))))
          (map (lambda (body) (field (string->json body) "report"))
               (vector->list (evaluate (format "window.__relay.log.slice(~a)" from))))))

(define v (layout:selected-view))

(define (host) (format "document.getElementById('view-~a')" (views:id v)))

(define (scroller) (format "scrollBox(document.getElementById('view-~a'))" (views:id v)))

(define (middle)
  (vector->list (evaluate (format "(() => { const r = ~a.getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; })()" (host)))))

(define (wheel! turn)
  (let ([at (middle)])
    (mouse! "mouseWheel" (car at) (cadr at) (cons "deltaX" 0) (cons "deltaY" turn))))

(define (rests from) (filter (lambda (item) (field item "rest")) (reports-from from v)))

(define (wheel-to-rest! turn)
  (let ([from (posts)])
    (wheel! turn)
    (test-runner:wait-until (lambda () (pair? (rests from))))
    (settle! v)))

(define (frames! n)
  (evaluate (format "(async () => { for (let i = 0; i < ~a; i++) await new Promise((done) => requestAnimationFrame(done)); return true; })()" n)))

;; Whether the first facts were raised before anything listened depends on
;; which of the page's scripts ran first. Either way the first facts that
;; were posted must hold the size, which facts nothing posted held before
;; them.
(test "the first facts of a page's view that are posted tell the view's size, whether or not facts were raised before anything listened, and Tuna has it"
  (test-runner:wait-until (lambda () (evaluate "window.__raised.some((e) => e.defaultPrevented)")))
  (settle! v)
  (check (evaluate "Array.isArray(window.__raised.find((e) => e.defaultPrevented).detail.cells)"))
  (let-values ([(columns rows) (views:body-size v (test-browser:client page))])
    (check (and (fixnum? columns) (fx> columns 10) (fixnum? rows) (fx> rows 10))))
  (check-equal? '#() (evaluate "window.__errors")))

(settle! v)

(define (press-bar-and-release!)
  (let* ([box (evaluate (format "(() => { const s = ~a; const r = s.getBoundingClientRect(); return [r.right - (s.offsetWidth - s.clientWidth) / 2, r.top + r.height / 2]; })()"
                          (scroller)))]
         [x (vector-ref box 0)] [y (vector-ref box 1)])
    (mouse! "mousePressed" x y (cons "button" "left") (cons "buttons" 1) (cons "clickCount" 1))
    (let ([pinned (evaluate (format "~a.style.blockSize !== ''" (scroller)))])
      (mouse! "mouseReleased" x y (cons "button" "left") (cons "buttons" 0) (cons "clickCount" 1))
      pinned)))

(test "through a wheel, a press on the bar, a rest, a step, a placement and following the cursor, the page writes no attribute on a view's element and no style on anything it holds but a stand-in"
  (evaluate "window.__writes = []; true")
  (wheel-to-rest! 900)
  (check (press-bar-and-release!))
  (settle! v)
  (test-browser:press! page "C-v")
  (settle! v)
  (views:place! v (document:line-start (buffers:document b) 300) (views:edge start))
  (settle! v)
  (do ([k 0 (+ k 1)]) ((= k 60)) (test-browser:press! page "C-n"))
  (settle! v)
  (check (> (evaluate "window.__writes.length") 0))
  (check-equal? '#()
    (evaluate
      (string-append
        "window.__writes.filter(([el, what]) => !(el.getRootNode() instanceof ShadowRoot)"
        " && !(what.startsWith('style ') && el.matches('.view-spacer[data-preserve-attr~=\"style\"]')))"
        ".map(([el, what]) => el.localName + '.' + el.className + ' ' + what)")))
  (check-equal? '#() (evaluate (format "[...~a.querySelectorAll('[style]')].filter((el) => !el.matches('.view-spacer')).map((el) => el.className)" (host)))))

(define noted (buffers:make (buffers:free-name "noted") (lines "noted" 20)))

(tables:set! views:span-properties 'surface-note (lambda (value) (list (cons "data-note" "$$a @b(1) c"))))
(tables:set! views:span-sources
  (lambda (view c start end) (if (eq? (views:buffer view) noted) (list (list 1 4 '((surface-note . #t)))) '()))
  1000)

(test "a data attribute drawn in a row reaches the page as drawn"
  (layout:switch-to-buffer noted)
  (settle! v)
  (check-equal? "$$a @b(1) c" (evaluate (format "~a.querySelector('[data-note]').getAttribute('data-note')" (host))))
  (layout:switch-to-buffer b)
  (settle! v))

(define (window-listeners)
  (let* ([window (test-browser:call
                   (lambda () (cdp-call (page-session page) "Runtime.evaluate" (list (cons "expression" "window")))))]
         [id (cdr (assoc "objectId" (cdr (assoc "result" window))))]
         [found (test-browser:call
                  (lambda () (cdp-call (page-session page) "DOMDebugger.getEventListeners" (list (cons "objectId" id)))))])
    (vector-length (cdr (assoc "listeners" found)))))

(test "a view's element that leaves the page leaves no listener on the window"
  (let ([before (window-listeners)])
    (test-browser:press! page "C-x 2")
    (test-browser:wait-for-applied page)
    (check (> (window-listeners) before))
    (test-browser:press! page "C-x 0")
    (test-browser:wait-for-applied page)
    (check-equal? before (window-listeners))))

(define (errors!) (vector->list (evaluate "window.__errors.splice(0)")))

(test "a prop that is no JSON object is refused by name and the page tells nothing on it; the next screen's prop is taken"
  (set! v (layout:selected-view))
  (settle! v)
  (check-equal? '() (errors!))
  (let ([good (evaluate (format "~a.getAttribute('place')" (host)))])
    (evaluate (format "~a.setAttribute('place', '{'); true" (host)))
    (frames! 2)
    (check-equal? '("Uncaught Error: tuna-scroller: the attribute place is \"{\"") (errors!))
    (let ([from (posts)])
      (wheel! 600)
      (test-runner:wait-until (lambda () (> (evaluate (format "~a.scrollTop" (scroller))) 0)))
      (frames! 20)
      (check-equal? '() (reports-from from v))
      (evaluate (format "~a.setAttribute('place', ~s); true" (host) good))
      (test-runner:wait-until (lambda () (pair? (reports-from from v))))
      (settle! v)
      (check-equal? '() (errors!)))))

(test "a place whose offset across, or the offset it was left at, or the offset a step starts from, is no number is refused by name as any prop is, and the next screen's place is taken"
  (settle! v)
  (check-equal? '() (errors!))
  (let ([good (evaluate (format "~a.getAttribute('place')" (host)))])
    (for-each
      (lambda (bad)
        (evaluate (format "~a.setAttribute('place', JSON.stringify({ ...JSON.parse(~s), ...~a })); true" (host) good bad))
        (frames! 2)
        (check-equal? (list (evaluate (format "'Uncaught Error: tuna-scroller: the attribute place is ' + JSON.stringify(~a.getAttribute('place'))" (host))))
                      (errors!)))
      '("{ x: 'far' }" "{ home: null }" "{ from: { to: [0, 0], x: 'far', left: [] } }"))
    (evaluate (format "~a.setAttribute('place', ~s); true" (host) good))
    (frames! 2)
    (settle! v)
    (check-equal? '() (errors!))))

(define (resize! width height)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride"
        (list (cons "width" width) (cons "height" height) (cons "deviceScaleFactor" 1) (cons "mobile" #f))))))

(define (raised what)
  (vector->list (evaluate (format "window.__raised.filter((e) => e.detail.~a).map((e) => JSON.stringify(e.detail))" what))))

(test "facts that nothing posts are raised again each frame, 120 frames running; then the page says so once and tells no more, through a scroll too; when the listener is back the facts are posted with the rest and the size that were in them, from where the view is then"
  (settle! v)
  (check-equal? '() (errors!))
  (let* ([name "data-on:tuna-facts__prevent"]
         [listener (evaluate (format "~a.getAttribute('~a')" (host) name))]
         [from (posts)])
    (check (string? listener))
    (evaluate (format "~a.removeAttribute('~a'); window.__raised = []; true" (host) name))
    (frames! 2)
    (wheel! 600)
    (test-runner:wait-until (lambda () (pair? (raised "rest"))))
    (resize! 900 600)
    (test-runner:wait-until (lambda () (pair? (raised "cells"))))
    (frames! 130)
    (check-equal? (list (format "Uncaught Error: tuna-scroller: nothing posts the facts of view-~a" (views:id v))) (errors!))
    (let ([last (string->json (evaluate "JSON.stringify(window.__raised.at(-1).detail)"))] [count (evaluate "window.__raised.length")]
          [offset (evaluate (format "~a.scrollTop" (scroller)))])
      (check-equal? 120 count)
      (wheel! 600)
      (test-runner:wait-until (lambda () (> (evaluate (format "~a.scrollTop" (scroller))) (+ offset 300))))
      (frames! 30)
      (check-equal? count (evaluate "window.__raised.length"))
      (check-equal? '() (reports-from from v))
      (evaluate (format "~a.setAttribute('~a', ~s); true" (host) name listener))
      (test-runner:wait-until (lambda () (pair? (rests from))))
      (settle! v)
      (check-equal? '() (errors!))
      (let ([posted (car (rests from))])
        (check (vector? (field last "cells")))
        (check-equal? (map (lambda (key) (field last key)) '("version" "x" "placed" "rest" "cells"))
                      (map (lambda (key) (field posted key)) '("version" "x" "placed" "rest" "cells")))
        (check (> (vector-ref (field posted "top") 0) (vector-ref (field last "top") 0)))))
    (resize! 1000 700)
    (settle! v)))

(test "batches that change nothing a settled page shows send it no screen"
  (settle! v)
  (let ([before (evaluate "window.__activity()")])
    (do ([k 0 (+ k 1)]) ((= k 10)) (test-runner:wait-for-batch))
    (frames! 10)
    (check-equal? before (evaluate "window.__activity()"))))
