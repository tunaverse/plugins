#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (haml) (buffers) (commands) (design-tokens) (keys) (layout) (tables) (views))

(define page (test-browser:open (page-options [width 800] [height 700])))

(commands:define-command (act) "Does nothing." (void))
(tables:define-table runs)
(tables:define-table ignores)
(for-each (lambda (key) (keys:bind! runs key act) (keys:bind! ignores key keys:ignore)) '("<mouse-1>" "<down-mouse-1>"))

(define box "display: block; inline-size: 300px; padding: 15px")

;; A node's element has no box of its own, so what is in it is drawn on.
(define (draw-samples node view)
  (let ([runs (views:keymap-mark runs)] [ignores (views:keymap-mark ignores)] [grid (views:grid-mark ignores #f 10 1)])
    (haml
      (:div
        (:div ([id "beside"] [style box]) "beside")
        (:div ([id "mark"] [data-tuna-at runs] [style box]) (:div ([id "in-mark"] [data-tuna-at ignores]) "an inert mark"))
        (:div ([id "span"] [data-tuna-at runs] [style box]) (:span ([id "in-span"] [data-click "inert"]) "an inert span"))
        (:div ([id "node"] [data-tuna-at runs] [style box]) (:div.node ([data-click "inert"]) (:div ([id "in-node"]) "an inert node")))
        (:div ([id "outer"] [data-tuna-at runs] [style box]) (:div ([id "in-outer"] [data-tuna-at runs]) "a clickable one"))
        (:div ([data-tuna-at grid] [style box]) (:span ([id "in-grid"] [data-click "clickable"]) "a link in a grid"))
        (:div ([style box]) (:span ([id "link"] [data-click "clickable"]) "a link"))))))

(buffers:define-kind samples (content atom) (draw draw-samples))

(define b (buffers:make (buffers:free-name "samples") "a\n\nb\n"))
(buffers:insert! b 2 (samples '()))
(layout:switch-to-buffer b)
(test-browser:wait-for-applied page)

(define (the id) (test-browser:call (lambda () (car (page-query page (string-append "#" id))))))
(define (style id property) (let ([e (the id)]) (test-browser:call (lambda () (element-style e property)))))
(define (lit? id) (not (equal? "none" (style id "background-image"))))

;; element-hover! goes to the middle, which is the element inside, so an
;; event is sent to the padding instead.
(define (mouse! type id)
  (let* ([e (the id)] [r (test-browser:call (lambda () (element-box e)))] [move? (string=? type "mouseMoved")])
    (test-browser:call
      (lambda ()
        (cdp-call (page-session page) "Input.dispatchMouseEvent"
          (list (cons "type" type)
                (cons "x" (inexact (+ (rectangle-x r) 5)))
                (cons "y" (inexact (+ (rectangle-y r) (/ (rectangle-height r) 2))))
                (cons "button" (if move? "none" "left"))
                (cons "clickCount" (if move? 0 1))))))))

(define (lit-under pointer . ids)
  (mouse! "mouseMoved" pointer)
  (map lit? ids))

(test "a clickable element lights under the pointer, but not while the pointer is on an inert one inside it"
  (for-each
    (lambda (outer)
      (check-equal? '(#f) (lit-under "beside" outer))
      (check-equal? '(#t) (lit-under outer outer))
      (check-equal? '(#f) (lit-under (string-append "in-" outer) outer))
      (check-equal? '(#t) (lit-under outer outer)))
    '("mark" "span" "node")))

(test "clickable elements inside one another each light"
  (check-equal? '(#t #f) (lit-under "outer" "outer" "in-outer"))
  (check-equal? '(#t #t) (lit-under "in-outer" "outer" "in-outer")))

(test "a link inside a grid neither lights nor takes the pointer's hand, since a click there is the grid's"
  (check-equal? '(#t) (lit-under "link" "link"))
  (check-equal? '(#f) (lit-under "in-grid" "in-grid"))
  (check-equal? '("pointer" #f) (list (style "link" "cursor") (equal? "pointer" (style "in-grid" "cursor")))))

(test "a press darkens a clickable element, but not one whose inert part is pressed"
  (define (pressed-look target outer)
    (mouse! "mouseMoved" target)
    (let ([before (style outer "background-image")])
      (mouse! "mousePressed" target)
      (let ([during (style outer "background-image")])
        (mouse! "mouseReleased" target)
        (list (equal? "none" during) (equal? before during)))))
  (check-equal? '(#f #f) (pressed-look "outer" "outer"))
  (check-equal? '(#t #t) (pressed-look "in-mark" "mark"))
  (check-equal? '(#t #t) (pressed-look "in-node" "node")))
