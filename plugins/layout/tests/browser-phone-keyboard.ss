#!tuna
(import (tuna) (options) (test) (test-runner) (test-browser) (cdp) (cdp page) (buffers) (layout) (views) (editing) (status-line) (echo-area))

;; A browser that shrinks only what is seen of the page, as Safari before
;; 27.3 does, is played by the page: keyboard gives the height left and
;; how far the browser has scrolled the page under it.
(define page
  (test-browser:open (page-options [width 390] [height 844])
    "(() => { const vv = visualViewport; const seen = {};
       for (const name of ['height', 'offsetTop', 'scale']) {
         const real = Object.getOwnPropertyDescriptor(VisualViewport.prototype, name).get;
         Object.defineProperty(vv, name, { get: () => seen[name] ?? real.call(vv) });
       }
       window.see = (now, type = 'resize') => { for (const k of Object.keys(seen)) delete seen[k]; Object.assign(seen, now); vv.dispatchEvent(new Event(type)); return 0; };
     })();"))

(define (cdp! method . params)
  (test-browser:call (lambda () (cdp-call (page-session page) method params))))
(define (evaluate expression)
  (define (field alist name) (cdr (assoc name alist)))
  (field (field (cdp! "Runtime.evaluate" (cons "expression" expression) (cons "returnByValue" #t)) "result") "value"))
(define (size! width height)
  (cdp! "Emulation.setDeviceMetricsOverride" (cons "width" width) (cons "height" height) (cons "deviceScaleFactor" 2) (cons "mobile" #t))
  (test-runner:wait-until (lambda () (evaluate (format "innerWidth === ~a && innerHeight === ~a" width height))))
  (evaluate "new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(done))), 0"))

(define (edges selector)
  (evaluate (format "(() => { const r = document.querySelector('~a').getBoundingClientRect(); return `${Math.round(r.top)} ${Math.round(r.bottom)}` })()" selector)))
(define (open?) (evaluate "document.documentElement.hasAttribute('data-on-screen-keyboard')"))
(define (wait-open! yes?) (test-runner:wait-until (lambda () (eq? yes? (open?)))))

(define short (buffers:make (buffers:free-name "short") "one\ntwo\n"))
(define long (buffers:make (buffers:free-name "long") (apply string-append (map (lambda (i) (format "line ~a\n" i)) (iota 300)))))
(define wide (buffers:make (buffers:free-name "wide") (string-append (make-string 400 #\x) "\n")))
(options:set! views:wrap-lines #f)
(define (show! b)
  (layout:switch-to-buffer b)
  (test-browser:wait-for-applied page))
(show! short)

(test "with a mouse, nothing seen of the page changes it"
  (evaluate "see({ height: 500 })")
  (check-equal? "0 844" (edges "main"))
  (check (not (open?)))
  (evaluate "see({})"))

(size! 390 844)
(test-browser:emulate-touch! page)

(test "the page ends where the keyboard begins, whatever its height, and follows the browser's scroll"
  (for-each
    (lambda (height)
      (evaluate (format "see({ height: ~a, offsetTop: 60 })" height))
      (check-equal? (format "60 ~a" (+ 60 height)) (edges "main"))
      (check (open?))
      (evaluate "see({})")
      (check-equal? "0 844" (edges "main"))
      (check (not (open?))))
    '(508 620)))

(test "an iPad's bar of shortcuts takes its room and is no keyboard"
  (evaluate "see({ height: 789 })")
  (check-equal? "0 789" (edges "main"))
  (check (not (open?)))
  (evaluate "see({})"))

(test "in a browser that shrinks the page itself the keyboard opens and closes too"
  (size! 390 508)
  (wait-open! #t)
  (check-equal? "0 508" (edges "main"))
  (size! 390 844)
  (wait-open! #f))

(test "text losing the focus does not close it, nor does turning the phone, whose keyboard then closes"
  (evaluate "see({ height: 508 })")
  (evaluate "document.activeElement.blur(), 0")
  (check (open?))
  (size! 844 390)
  (evaluate "see({ height: 190 })")
  (check (open?))
  (check-equal? "0 190" (edges "main"))
  (evaluate "see({})")
  (check (not (open?)))
  (check-equal? "0 390" (edges "main"))
  (size! 390 844)
  (check (not (open?))))

(test "the page follows a scroll that changes no height"
  (evaluate "see({ height: 508 })")
  (evaluate "see({ height: 508, offsetTop: 40 }, 'scroll')")
  (check-equal? "40 548" (edges "main"))
  (evaluate "see({})"))

(test "a mouse that arrives while it is open closes it"
  (evaluate "see({ height: 508 })")
  (check (open?))
  (cdp! "Emulation.setTouchEmulationEnabled" (cons "enabled" #f))
  (cdp! "Emulation.setDeviceMetricsOverride" (cons "width" 390) (cons "height" 844) (cons "deviceScaleFactor" 2) (cons "mobile" #f))
  (wait-open! #f)
  (check-equal? "0 844" (edges "main"))
  (evaluate "see({})")
  (test-browser:emulate-touch! page)
  (size! 390 844))

(test "a pinch changes nothing"
  (evaluate "see({ height: 422, scale: 2 })")
  (check-equal? "0 844" (edges "main"))
  (check (not (open?)))
  (evaluate "see({})"))

;; Whether the page refused a finger's drag, which would else move the
;; whole page over the keyboard.
(evaluate "window.refused = []; window.addEventListener('touchmove', (e) => refused.push(e.defaultPrevented)), 0")
(define (refused? x y dx dy)
  (evaluate "refused.length = 0, 0")
  (test-browser:touch-down! page 1 (make-point x y))
  (for-each (lambda (i) (test-browser:touch-move! page 1 (make-point (+ x (* i dx)) (+ y (* i dy))))) '(1 2 3 4 5 6))
  (test-browser:touch-up! page 1)
  (evaluate "refused.includes(true)"))
(define (first-line) (evaluate "document.querySelector('.view-lines').getBoundingClientRect().top"))

(test "over the keyboard a drag down moves no page where nothing scrolls, and scrolls what does"
  (evaluate "see({ height: 508 })")
  (show! short)
  (check (refused? 200 200 0 -12))
  (check (refused? 200 490 0 -12))
  (show! wide)
  (check (refused? 200 200 0 -12))
  (check (not (refused? 200 (+ 8 (first-line)) -12 0)))
  (show! long)
  (let ([before (first-line)])
    (check (not (refused? 200 300 0 -20)))
    (test-runner:wait-until (lambda () (< (first-line) (- before 20)))))
  (check (refused? 200 490 0 -12)))

(test "selected text keeps its drags, and with no keyboard every drag is the browser's"
  (show! short)
  (views:with-view (layout:selected-view) (editing:mark-whole-buffer))
  (test-browser:wait-for-applied page)
  (check (not (refused? 60 (+ 8 (first-line)) 0 12)))
  (check (refused? 200 490 0 -12))
  (views:set-cursor! (car (views:cursors (layout:selected-view))) 1 #f)
  (test-browser:wait-for-applied page)
  (let ([at (make-point 60 (+ 8 (first-line)))])
    (evaluate "refused.length = 0, 0")
    (test-browser:touch-down! page 1 at)
    (evaluate "getSelection().modify('extend', 'forward', 'word'), 0")
    (test-browser:touch-move! page 1 (make-point 60 (+ 30 (first-line))))
    (test-browser:touch-up! page 1)
    (check (not (evaluate "refused.includes(true)"))))
  (evaluate "see({})")
  (check (not (refused? 200 (- 844 30) 0 -12))))
