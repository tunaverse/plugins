(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (views) (layout) (buffers)
        (minibuffer) (completion) (completion-list) (command-picker)
        (web-test relay) (views-test settled))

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

(define file ".layout-view.selected > .view-frame > .view")

(define listed ".view .view:has(.completion-row)")

(define b (buffers:make (buffers:free-name "long")
            (apply string-append (map (lambda (i) (format "line ~a\n" i)) (iota 500)))))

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
                                               " return [v.offsetWidth - v.clientWidth, r.top, r.right, r.bottom]; })()")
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

(test "a wheel over a view inside another's content scrolls the inner view alone, and its rest is told under the inner view's number and no other's"
  (test-browser:press! page "M-x")
  (test-browser:wait-for-applied page)
  (let* ([ids (evaluate (format (string-append "(() => { const inner = document.querySelector('~a');"
                                               " return [Number(inner.dataset.view), Number(inner.parentElement.closest('.view').dataset.view)]; })()")
                          listed))]
         [inner (vector-ref ids 0)] [outer (vector-ref ids 1)]
         [at (evaluate (format "(() => { const r = document.querySelector('~a').getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; })()"
                         listed))])
    (settle! inner)
    (let ([from (posts)])
      (mouse! "mouseWheel" (vector-ref at 0) (vector-ref at 1) (cons "deltaX" 0) (cons "deltaY" 240))
      (test-runner:wait-until (lambda () (memv inner (rests-from from))))
      (settle! inner)
      (check (> (evaluate (format "document.getElementById('view-~a').scrollTop" inner)) 0))
      (check-equal? 0 (evaluate (format "document.getElementById('view-~a').scrollTop" outer)))
      (check-equal? '() (remv inner (rests-from from)))))
  (test-browser:press! page "C-g"))
