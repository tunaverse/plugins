#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (views) (layout) (buffers) (document) (options)
        (web-test relay) (views-test settled) (views-test box))

;; No mouse event is sent to this page: Chromium answers no touch after
;; a wheel made through the same session.
(define page (test-browser:open (page-options [width 1000] [height 700] [color-scheme (color-scheme light)]) web-test/relay:script))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define (settle! v) (views-test/settled:settle! page (views:id v)))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

;; Every line is as long as every other, each rewrite differs from the
;; last in the end of every line, and the ends hold the same letters in
;; another order, so every line is as wide as it was in whatever font.
(define (text tail)
  (apply string-append
    (map (lambda (i)
           (string-append (if (< i 100) (if (< i 10) "00" "0") "") (number->string i) " " (make-string 100 #\z)
                          (apply string-append (make-list 100 tail)) "\n"))
         (iota 200))))

(define tails '("ab" "ba"))

(define b (buffers:make (buffers:free-name "wide") (text "ab")))

(buffers:with-buffer b (options:set-local! views:wrap-lines #f))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (rewrite!)
  (let ([point (views:point v)])
    (set! tails (reverse tails))
    (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) (text (car tails)))
    (views:set-point! v point)))

(define (view-js expression)
  (evaluate (format "(() => { const view = document.getElementById('view-~a'); return ~a; })()" (views:id v) expression)))

(define (offset) (view-js "scrollBox(view).scrollLeft"))

(define (caret-in)
  (view-js "caretOf(view).getBoundingClientRect().left - scrollBox(view).getBoundingClientRect().left - scrollBox(view).clientLeft"))

(define (margin) (view-js "parseFloat(getComputedStyle(scrollBox(view)).scrollPaddingLeft)"))

(define (posts) (evaluate "window.__relay.log.length"))

(define (rests-from from)
  (filter (lambda (item) (and item (equal? "view" (field item "type")) (eqv? (views:id v) (field item "id")) (field item "rest")))
          (map (lambda (body) (field (string->json body) "report"))
               (vector->list (evaluate (format "window.__relay.log.slice(~a)" from))))))

(define (touch! type . at)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchTouchEvent"
        (list (cons "type" type)
              (cons "touchPoints"
                    (list->vector (map (lambda (p) (list (cons "x" (inexact (car p))) (cons "y" (inexact (cdr p))) (cons "id" 1))) at))))))))

(define (frames! n)
  (evaluate (format "(async () => { for (let i = 0; i < ~a; i++) await new Promise((done) => requestAnimationFrame(done)); return true; })()" n)))

(define (finger-to! x y)
  (let ([before (offset)])
    (touch! "touchMove" (cons x y))
    (test-runner:wait-until (lambda () (not (= before (offset)))))
    (frames! 4)))

(test-browser:wait-for-applied page)
(evaluate "document.fonts.ready.then(() => true)")
(views:set-point! v (+ (document:line-start (buffers:document b) 100) 60))
(settle! v)

(test-browser:call
  (lambda () (cdp-call (page-session page) "Emulation.setTouchEmulationEnabled" (list (cons "enabled" #t) (cons "maxTouchPoints" 5)))))

(test "while a finger holds the view and scrolls it sideways, a rewrite that puts point back moves nothing; the finger scrolls on, its lift is seen though the row it began on is gone, and the view stays where it left it through the next rewrite"
  (let* ([at (vector->list (view-js "(() => { const r = view.getBoundingClientRect(); return [r.right - 100, r.top + r.height / 2]; })()"))]
         [x (car at)] [y (cadr at)])
    (touch! "touchStart" (cons x y))
    (finger-to! (- x 60) y)
    (let ([held (offset)])
      (check (> held 0))
      (rewrite!)
      (test-browser:wait-for-applied page)
      (frames! 4)
      (check-equal? held (offset))
      (finger-to! (- x 60 (- (caret-in) 30)) y)
      (let ([from (posts)] [left (offset)])
        (check (> left held))
        (touch! "touchEnd")
        (test-runner:wait-until (lambda () (pair? (rests-from from))))
        (settle! v)
        (check-equal? left (offset))
        (check (< 0 (caret-in) (margin)))
        (rewrite!)
        (settle! v)
        (check-equal? left (offset))))))
