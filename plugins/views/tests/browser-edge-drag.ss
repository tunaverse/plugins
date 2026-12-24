#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (document) (options) (editing) (web) (timers)
        (keys) (commands) (views-test settled))

(define page (test-browser:open (page-options [width 1000] [height 700])))

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(evaluate views-test/settled:install-js)

(define (mouse! type x y buttons)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchMouseEvent"
        (list (cons "type" type) (cons "x" x) (cons "y" y) (cons "button" "left") (cons "buttons" buttons) (cons "clickCount" 1))))))

(define stray 0)

;; The drag's own keymap goes with its page, so a tick after that reaches
;; this binding.
(commands:define-command (count-stray) "Counts a pointer's move that no drag took." (set! stray (+ stray 1)))

(keys:bind! keys:global "<mouse-movement>" count-stray)

(test "a page closed in the middle of a drag past its view's edge gets no more ticks"
  (let ([b (buffers:make (buffers:free-name "rows") (apply string-append (map (lambda (i) (format "line ~a of short text\n" i)) (iota 300))))])
    (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
    (layout:switch-to-buffer b)
    (test-browser:wait-for-applied page)
    (let* ([v (layout:selected-view)] [c (test-browser:client page)]
           [line (lambda () (document:line (buffers:document b) (views:point v)))]
           [box (begin
                  (evaluate (format "window.__settled(~a)" (views:id v)))
                  (evaluate (format "(() => { const r = document.getElementById('view-~a').getBoundingClientRect(); return [Math.round(r.left + 60), Math.round(r.top + 40), Math.round(r.bottom + 20)] })()"
                                    (views:id v))))]
           [x (vector-ref box 0)] [y (vector-ref box 1)])
      (mouse! "mousePressed" x y 1)
      (mouse! "mouseMoved" x (+ y 30) 1)
      (mouse! "mouseMoved" x (vector-ref box 2) 1)
      (let ([pressed (line)])
        (test-runner:wait-until (lambda () (>= (line) (+ pressed 5)))))
      ;; From here a tick runs only when the test moves the clock, so the
      ;; ticks after the page went are counted, not raced.
      (timers:hold-clock!)
      (test-browser:close! page)
      (test-runner:wait-until (lambda () (not (memq c (web:clients)))))
      (let ([left-at (line)])
        (set! stray 0)
        (timers:advance! 2)
        (check-equal? (list left-at 0) (list (line) stray)))
      (timers:release-clock!))))
