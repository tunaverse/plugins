#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (document) (options) (editing)
        (views-test settled) (views-test box) (views-test previews) (views-test text))

;; No mouse event is sent to the phone: Chromium answers no touch after a
;; wheel made through the same session.
(define phone (test-browser:open (page-options [width 390] [height 700]) views-test/previews:script))
(define desktop (test-browser:open (page-options [width 1100] [height 500]) views-test/previews:script))

(define (evaluate page js) (views-test/settled:evaluate page js))

(for-each (lambda (p) (views-test/box:install! p) (evaluate p views-test/settled:install-js)) (list phone desktop))

(define b (buffers:make (buffers:free-name "shared") (string-append (views-test/text:lines 300) "typed")))
(define (line-start n) (document:line-start (buffers:document b) n))

(buffers:with-buffer b (options:set-local! views:foot-start (lambda (view) (line-start 301))))
(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (settle!)
  (for-each (lambda (p) (views-test/settled:settle! p (views:id v))) (list phone desktop phone)))

(define (view-js page expression)
  (evaluate page (format "(() => { const view = document.getElementById('view-~a'); const box = scrollBox(view); const foot = view.shadowRoot.getElementById('foot'); return ~a; })()"
                         (views:id v) expression)))

(define (offset page) (view-js page "box.scrollTop"))
(define (top-row page)
  (view-js page "(() => { const t = box.getBoundingClientRect().top; return [...view.children[1].querySelectorAll('.line')].find((l) => l.getBoundingClientRect().bottom > t + 1).textContent; })()"))
(define (caret-shown? page) (let ([c (views-test/previews:caret page v)]) (and c (vector-ref c 2))))

(define (at expression) (let ([p (view-js phone expression)]) (make-point (vector-ref p 0) (vector-ref p 1))))
(define (middle-of box) (at (format "(() => { const r = ~a.getBoundingClientRect(); return [r.left + 100, (r.top + r.bottom) / 2]; })()" box)))

(define (swipe! from dy)
  (test-browser:touch-down! phone 1 from)
  (do ([k 1 (+ k 1)]) ((= k 11))
    (test-browser:touch-move! phone 1 (make-point (point-x from) (+ (point-y from) (* dy (/ k 10)))))
    (evaluate phone "new Promise((done) => requestAnimationFrame(() => done(true)))"))
  (test-browser:touch-up! phone 1)
  (settle!))

(define (end) (- (document:length (buffers:document b)) 1))

(test-browser:emulate-touch! phone)
(views:set-point! v (end))
(settle!)

(test "a finger scrolls the part above on a phone, the desktop goes along, and point stays in the foot, in sight on both"
  (swipe! (middle-of "box") -200)
  (check (< 100 (offset phone) 260))
  (test-runner:wait-until (lambda () (equal? (top-row phone) (top-row desktop))) (lambda () (list (top-row phone) (top-row desktop))))
  (check-equal? (end) (views:point v))
  (check-equal? '(#t #t) (map caret-shown? (list phone desktop))))

(test "a tap in the foot with point above it puts point there, in text the browser then edits"
  (views:set-point! v (line-start 20))
  (settle!)
  (let ([p (at "(() => { const r = view.children[3].querySelector('.line').getBoundingClientRect(); return [r.left + 14, (r.top + r.bottom) / 2]; })()")])
    (test-browser:touch-down! phone 1 p)
    (test-browser:touch-up! phone 1))
  (test-runner:wait-until (lambda () (>= (views:point v) (line-start 301))))
  (settle!)
  (check-equal? #t (view-js phone "document.activeElement === view.children[3]")))

(test "on each page the foot takes two fifths of its own view, and a finger scrolls it alone"
  (buffers:insert! b (end) (views-test/text:lines 60))
  (views:set-point! v (end))
  (settle!)
  (check-equal? '(#t #t) (map (lambda (p) (view-js p "Math.abs(foot.offsetHeight - 0.4 * view.clientHeight) < 1.5")) (list phone desktop)))
  (check-equal? '(#t #t) (map caret-shown? (list phone desktop)))
  (let ([before (offset phone)] [inside (view-js phone "foot.scrollTop")])
    (swipe! (middle-of "foot") 100)
    (check (< (view-js phone "foot.scrollTop") inside))
    (check-equal? before (offset phone))
    (check (caret-shown? desktop)))
  (check-equal? '(#() #()) (map views-test/previews:errors (list phone desktop))))
