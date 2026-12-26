#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (views) (layout) (buffers) (document) (options)
        (web-test relay) (views-test settled) (views-test box))

;; Chromium keeps a box's offsets in their ranges, so Safari's bounce is
;; played by the page: the offsets read run past a range, and the text is
;; drawn as much the other way. The content's own box stays, which the
;; scroll ranges are measured by.
(define (bounce-js id)
  (format "(() => { const view = document.getElementById('view-~a'); const box = scrollBox(view);
             let past = [0, 0];
             for (const [name, axis] of [['scrollLeft', 0], ['scrollTop', 1]]) {
               const real = Object.getOwnPropertyDescriptor(Element.prototype, name);
               Object.defineProperty(box, name, { configurable: true, get: () => real.get.call(box) + past[axis], set: (to) => real.set.call(box, to) });
             }
             window.bounce = (across, along) => {
               past = [across, along];
               view.shadowRoot.getElementById('text').style.translate = `${-across}px ${-along}px`;
               box.dispatchEvent(new Event('scroll'));
               return true;
             };
             return true; })()"
    id))

(define (open-phone)
  (let ([page (test-browser:open (page-options [width 390] [height 700]) web-test/relay:script)])
    (views-test/box:install! page)
    (views-test/settled:evaluate page views-test/settled:install-js)
    (test-browser:call
      (lambda () (cdp-call (page-session page) "Emulation.setTouchEmulationEnabled" (list (cons "enabled" #t) (cons "maxTouchPoints" 5)))))
    page))

(define page (open-phone))

(define (evaluate js) (views-test/settled:evaluate page js))

(define (view-js v expression)
  (evaluate (format "(() => { const view = document.getElementById('view-~a'); const box = scrollBox(view); return ~a; })()" (views:id v) expression)))

(define (frames!)
  (evaluate "(async () => { for (let i = 0; i < 4; i++) await new Promise((done) => requestAnimationFrame(done)); return true; })()"))

(define (settle! v) (views-test/settled:settle! page (views:id v)))

(define (show! name text tail?)
  (let ([b (buffers:make (buffers:free-name name) text)])
    (when tail? (buffers:with-buffer b (options:set-local! views:tail #t)))
    (layout:switch-to-buffer b)
    (let ([v (layout:selected-view)])
      (when tail? (views:set-point! v (document:length (buffers:document b))))
      (test-browser:wait-for-applied page)
      (settle! v)
      v)))

(define (lines n line) (apply string-append (map line (iota n))))

(define (top-line v)
  (view-js v (string-append
               "(() => { const top = box.getBoundingClientRect().top;"
               " const line = [...view.querySelectorAll('.line')].find((l) => l.getBoundingClientRect().bottom > top);"
               " return line === undefined ? '' : line.textContent.slice(0, 8); })()")))

(define (touch! type . at)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchTouchEvent"
        (list (cons "type" type)
              (cons "touchPoints"
                    (list->vector (map (lambda (p) (list (cons "x" (inexact (car p))) (cons "y" (inexact (cdr p))) (cons "id" 1))) at))))))))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (rests v from)
  (filter (lambda (item) (and item (equal? "view" (field item "type")) (eqv? (views:id v) (field item "id")) (field item "rest")))
          (map (lambda (body) (field (string->json body) "report"))
               (vector->list (evaluate (format "window.__relay.log.slice(~a)" from))))))

(define (posts) (evaluate "window.__relay.log.length"))

;; A fling would still be running where the test reads the view, so the
;; finger holds still before it lifts.
(define (drag! v dy)
  (let* ([from (posts)] [y (if (< dy 0) 600 100)] [to (cons 200 (+ y dy))])
    (touch! "touchStart" (cons 200 y))
    (do ([k 1 (+ k 1)]) ((> k 8)) (touch! "touchMove" (cons 200 (+ y (/ (* dy k) 8)))))
    (evaluate "new Promise((done) => setTimeout(() => done(true), 300))")
    (touch! "touchMove" to)
    (touch! "touchEnd")
    (test-runner:wait-until (lambda () (pair? (rests v from))))
    (settle! v)))

(define (comes-back tail?)
  (let ([v (show! "read" (lines 600 (lambda (i) (format "line ~a of a buffer, long enough to wrap on a phone\n" i))) tail?)])
    (evaluate (bounce-js (views:id v)))
    (evaluate "bounce(-2, 0)")
    (frames!)
    (let ([start (top-line v)])
      (drag! v (if tail? 400 -400))
      (let ([left (top-line v)])
        (check (not (equal? start left)))
        (test-browser:call (lambda () (page-close! page)))
        (set! page (open-phone))
        (settle! v)
        (check-equal? left (top-line v))))))

(test "a view a finger scrolled, its sideways bounce still below 0 at rest, comes back where the finger left it on a page loaded again"
  (comes-back #f))

(test "so does a view that tails, scrolled up from its end"
  (comes-back #t))

(define (told v across along)
  (let ([from (posts)])
    (view-js v "(box.dispatchEvent(Object.assign(new Event('touchstart'), { touches: [1] })), true)")
    (view-js v (format "(box.scrollLeft = ~a, box.scrollTop = ~a, true)" (car along) (cdr along)))
    (frames!)
    (evaluate (format "bounce(~a, ~a)" (car across) (cdr across)))
    (frames!)
    (view-js v "(box.dispatchEvent(Object.assign(new Event('touchend'), { touches: [] })), box.dispatchEvent(new Event('scrollend')), true)")
    (test-runner:wait-until (lambda () (pair? (rests v from))))
    (evaluate "bounce(0, 0)")
    (settle! v)
    (car (rests v from))))

(define (rows-near? a b)
  (and (= (vector-ref a 0) (vector-ref b 0)) (< (abs (- (vector-ref a 1) (vector-ref b 1))) 0.05)))

(define (pieces-near? a b)
  (and (= (vector-length a) (vector-length b))
       (for-all (lambda (x y)
                  (and (= (vector-ref x 0) (vector-ref y 0)) (= (vector-ref x 1) (vector-ref y 1))
                       (< (abs (- (vector-ref x 2) (vector-ref y 2))) 0.01)))
                (vector->list a) (vector->list b))))

;; Far enough from every end that a rest there is told after one at it.
(define middle '(300 . 1000))

(test "an offset a bounce takes past either end of either range is told as that end"
  (let ([v (show! "bounced" (lines 100 (lambda (i) (format "~a ~a\n" i (make-string 3000 #\x)))) #f)])
    (buffers:with-buffer (views:buffer v) (options:set-local! views:wrap-lines #f))
    (test-browser:wait-for-applied page)
    (settle! v)
    (evaluate (bounce-js (views:id v)))
    (for-each
      (lambda (end)
        (let* ([offsets (car end)] [past (cdr end)]
               [to (lambda () (cons (car offsets) (cdr offsets)))]
               ;; A first visit draws the rows and pieces there.
               [_ (told v '(0 . 0) (to))]
               [_ (told v '(0 . 0) middle)]
               [there (told v '(0 . 0) (to))]
               [_ (told v '(0 . 0) middle)]
               [width (view-js v "box.scrollWidth")]
               [bounced (told v past (to))])
          ;; The range measured by the text may move a little, never by
          ;; the bounce.
          (check (< (view-js v "box.scrollWidth") (+ width 30)))
          (check (rows-near? (field there "top") (field bounced "top")))
          (check (rows-near? (field there "bottom") (field bounced "bottom")))
          (check (< (abs (- (field bounced "x")
                            (view-js v (format "Math.min(~a, box.scrollWidth - box.clientWidth) / parseFloat(getComputedStyle(view.shadowRoot.getElementById('cell')).inlineSize)"
                                         (car offsets)))))
                    0.2))
          (check (pieces-near? (field there "left") (field bounced "left")))))
      ;; The offsets at an end, and how far past it the bounce goes.
      '(((0 . 1000) . (-60 . 0))
        ((100000000 . 1000) . (60 . 0))
        ((300 . 0) . (0 . -60))
        ((300 . 100000000) . (0 . 60))))))
