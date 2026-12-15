(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (tables) (web) (keys) (commands) (views)
        (layout) (buffers) (document) (web-test relay) (views-test settled))

;; A view drawn in another's lines is as tall as its content, and so
;; scrolls nothing, unless what draws it gives it a height.
(call-with-output-file (string-append (getenv "HOME") "/.config/tuna/nested.css")
  (lambda (p) (put-string p ".view-lines .view { block-size: 200px; }\n"))
  'replace)

(tables:set! web:stylesheets 'nested "nested.css")

(define clicked #f)

(commands:define-command (note-click [event (keys:command-event)])
  "Keeps the view and the position EVENT's click names."
  (let ([posn (keys:event-start event)])
    (set! clicked (list (views:posn-view posn) (views:posn-point posn)))))

(keys:bind! keys:global "<down-mouse-1>" keys:ignore)
(keys:bind! keys:global "<mouse-1>" note-click)
(test-runner:wait-for-batch)

(define page (test-browser:open (page-options [width 1000] [height 700]) web-test/relay:script))

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(evaluate views-test/settled:install-js)

(define (settle! id)
  (test-browser:wait-for-applied page)
  (evaluate (format "window.__settled(~a)" id)))

(define (mouse! type x y . more)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchMouseEvent"
        (append (list (cons "type" type) (cons "x" (inexact x)) (cons "y" (inexact y))) more)))))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (posts) (evaluate "window.__relay.log.length"))

(define (posts-from from)
  (map string->json (vector->list (evaluate (format "window.__relay.log.slice(~a)" from)))))

(define (items-from from kind type)
  (filter (lambda (item) (and item (equal? type (field item "type"))))
          (map (lambda (body) (field body kind)) (posts-from from))))

(define file ".layout-view.selected > .view")

(define (lines name n) (apply string-append (map (lambda (i) (format "~a ~a\n" name (+ i 1))) (iota n))))

(define b (buffers:make (buffers:free-name "long") (lines "line" 500)))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(settle! (views:id v))

;; Listeners of one target run in the order added, so this one, added
;; after the page's own, sees what they made of each press.
(evaluate "window.__presses = []; window.addEventListener('mousedown', (e) => window.__presses.push(e.defaultPrevented)); true")

(define (presses!) (vector->list (evaluate "window.__presses.splice(0)")))

;; The view keeps a gutter for its scroll bar, so the bar has a width
;; and a press in the gutter is on it.
(test "a press on a view's own scroll bar is left to the browser and the page posts no input for it; a click on the text beside it is taken, and posts one press and one release, numbered one after the other"
  (let* ([box (evaluate (format (string-append "(() => { const v = document.querySelector('~a'); const r = v.getBoundingClientRect();"
                                               " return [v.shadowRoot.getElementById('scroller').offsetWidth - v.shadowRoot.getElementById('scroller').clientWidth, r.top, r.right, r.bottom]; })()")
                          file))]
         [gutter (vector-ref box 0)] [top (vector-ref box 1)] [right (vector-ref box 2)] [bottom (vector-ref box 3)]
         [from (posts)])
    (check (> gutter 0))
    (let ([x (- right (/ gutter 2))] [y (/ (+ top bottom) 2)])
      (mouse! "mousePressed" x y (cons "button" "left") (cons "buttons" 1) (cons "clickCount" 1))
      (mouse! "mouseReleased" x y (cons "button" "left") (cons "buttons" 0) (cons "clickCount" 1)))
    (check-equal? '(#f) (presses!))
    (test-browser:click! page
      (test-browser:call
        (lambda ()
          (find (lambda (line) (< (+ top 50) (rectangle-y (element-box line)) (- bottom 50)))
                (page-query page (string-append file " .line"))))))
    (check-equal? '(#t) (presses!))
    (let ([pointer (items-from from "event" "pointer")])
      (check-equal? '("down" "up") (map (lambda (item) (field item "action")) pointer))
      (check-equal? (list (field (car pointer) "n") (+ (field (car pointer) "n") 1))
                    (map (lambda (item) (field item "n")) pointer)))))

(define (rests-from from)
  (map (lambda (item) (field item "id"))
       (filter (lambda (item) (field item "rest")) (items-from from "report" "view"))))

(define (scroll-top view) (evaluate (format "document.getElementById('view-~a').shadowRoot.getElementById('scroller').scrollTop" (views:id view))))

(define (overflows? view)
  (evaluate (format "(() => { const v = document.getElementById('view-~a'); return v.shadowRoot.getElementById('scroller').scrollHeight > v.shadowRoot.getElementById('scroller').clientHeight + 100; })()"
              (views:id view))))

(define (at-end? view)
  (evaluate (format "(() => { const v = document.getElementById('view-~a'); return v.shadowRoot.getElementById('scroller').scrollTop + v.shadowRoot.getElementById('scroller').clientHeight >= v.shadowRoot.getElementById('scroller').scrollHeight - 1; })()"
              (views:id view))))

(define (wheel! x y turn) (mouse! "mouseWheel" x y (cons "deltaX" 0) (cons "deltaY" turn)))

;; A wheel that moves nothing tells nothing, so the wheel over the outer
;; view that follows it shows where the wheels before it left that view.
(test "a view inside another's lines is clicked and scrolled on its own: a click in it names it and the place in its text, a wheel over it scrolls it alone and its rest is told under its number, and a wheel past its end does not scroll the view around it"
  (let* ([inner (views:make (buffers:make (buffers:free-name "inner") (lines "inner" 300)))]
         [around (buffers:make (buffers:free-name "outer") (lines "outer" 300))])
    (buffers:insert! around (document:line-start (buffers:document around) 3)
      (views:view (list (cons 'view (views:id inner)) (cons 'buffer (buffers:name (views:buffer inner))))))
    (layout:switch-to-buffer around)
    (let ([outer (layout:selected-view)])
      (settle! (views:id outer))
      (settle! (views:id inner))
      (check-equal? '(#t #t) (list (overflows? inner) (overflows? outer)))
      (test-browser:click! page
        (test-browser:call
          (lambda () (list-ref (page-query page (format "#view-~a .line" (views:id inner))) 3))))
      (check-equal? (list inner 4)
                    (list (car clicked) (document:line (buffers:document (views:buffer inner)) (cadr clicked))))
      (let* ([box (evaluate (format "(() => { const r = document.getElementById('view-~a').getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2, r.bottom]; })()"
                              (views:id inner)))]
             [x (vector-ref box 0)] [y (vector-ref box 1)] [below (+ (vector-ref box 2) 100)]
             [from (posts)])
        (wheel! x y 100000)
        (test-runner:wait-until (lambda () (and (memv (views:id inner) (rests-from from)) (at-end? inner))))
        (settle! (views:id inner))
        (check-equal? (list #t 0) (list (at-end? inner) (scroll-top outer)))
        (check-equal? '() (remv (views:id inner) (rests-from from)))
        (wheel! x y 2400)
        (wheel! x below 120)
        (test-runner:wait-until (lambda () (memv (views:id outer) (rests-from from))))
        (settle! (views:id outer))
        (check (<= 1 (scroll-top outer) 120))))))
