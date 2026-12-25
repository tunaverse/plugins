#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (haml) (views) (layout) (buffers) (document) (options) (tables) (web)
        (editing) (views-test md) (views-test text) (views-test box))

;; As a listing draws its columns, an entry's text starts well right of
;; the view's left edge.
(define (draw-entry node view)
  (haml (:div ([style "display: flex; white-space: pre"]) (:span "drwxr-xr-x 2 owner 4096 Nov 28 01:34 ")
          (views:draw-children view node))))

(buffers:define-kind entry (draw draw-entry))

(define page (test-browser:open (page-options [width 1000] [height 600] [color-scheme (color-scheme light)])))

(views-test/box:install! page)

(define long-name (string-append (make-string 300 #\z) "-fox-" (make-string 20 #\z)))

(define b
  (buffers:make (buffers:free-name "sideways")
    (views-test/md:doc '()
      (views-test/md:para '() (views-test/md:link '() "aaaaaaaaaa") "/" (views-test/md:link '() "klmnopqrst") "/\n")
      (entry '() "short-fox\n")
      (entry '() (string-append long-name "\n"))
      (views-test/md:para '() (make-string 200 #\x) "\n"))))

(buffers:with-buffer b (options:set-local! views:wrap-lines #f))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(test-browser:wait-for-applied page)

(define (column) (views:edges-across (views:edges v (test-browser:client page))))

;; The page says whether the character at P shows at all.
(define (shown? p)
  (pair? (cadr (car (views:watch (test-browser:client page) (list (list v (cons p (+ p 1)))))))))

(define (position-of text) (views-test/text:position-of v text))

(define (box selector) (test-browser:call (lambda () (element-box (car (page-query page selector))))))

(define (link-char-width)
  (let ([link (box (format "#view-~a .md-link" (views:id v)))])
    (/ (rectangle-width link) 10)))

(define scroll-report (tables:ref web:input-handlers "view"))

(define (rest? item) (eq? #t (let ([r (assoc "rest" item)]) (and r (cdr r)))))

;; The view's cell across, in px, as the page reads it.
(define (cell-width)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" (format "parseFloat(getComputedStyle(document.getElementById('view-~a').shadowRoot.getElementById('cell')).inlineSize)" (views:id v)))
                            (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

;; A hand's scroll is reported once it comes to rest, with the column,
;; and only then becomes the view's place, which a buffer the view
;; leaves keeps; so the wait is for that report, not the first that
;; moves the column.
(define (wheel! dx)
  (let ([before (column)] [view (box (format "#view-~a" (views:id v)))] [settled? #f])
    (tables:set! web:input-handlers "view"
      (lambda (c item)
        (when (rest? item) (set! settled? #t))
        (scroll-report c item)))
    (test-browser:call
      (lambda ()
        (page-wheel! page (make-point (+ (rectangle-x view) (/ (rectangle-width view) 2)) (+ (rectangle-y view) 40)) dx 0)))
    (test-runner:wait-until (lambda () (and settled? (not (= before (column))))))
    (tables:set! web:input-handlers "view" scroll-report)
    (test-browser:wait-for-applied page)))

(test "where lines do not wrap, the column at the left edge is 0 before any sideways scroll, though the first line is links"
  (check-equal? 0 (column)))

(test "scrolled sideways into a line of links, the offset at the left edge is told in the view's cells"
  (let ([px (+ (* 5 (link-char-width)) 1)])
    (wheel! px)
    (check-equal? (exact (round (/ px (cell-width)))) (column)))
  (wheel! -2000)
  (check-equal? 0 (column)))

(test "a watch shows what each line shows between the edges, wherever a line's text starts"
  (let ([short (position-of "short-fox")] [far (+ (position-of long-name) 301)] [x (position-of "xxxx")])
    (check (shown? short))
    (check (shown? (position-of "aaaaaaaaaa")))
    (check (not (shown? far)))
    (check (shown? x))
    (wheel! 100000)
    (check (not (shown? short)))
    (check (not (shown? (position-of "klmnopqrst"))))
    (check (shown? far))
    (check (not (shown? x)))
    (wheel! -100000)))

(define (stand-ins view keep?)
  (vector->list
    (cdr (assoc "value"
           (cdr (assoc "result"
                  (test-browser:call
                    (lambda ()
                      (cdp-call (page-session page) "Runtime.evaluate"
                        (list (cons "expression"
                                (format (string-append
                                          "(() => { const l = document.querySelector('#view-~a .line'), now = [l.firstElementChild, l.lastElementChild];"
                                          " if (~a) window.__held = now; return now.map((e, i) => e === window.__held[i] && e.matches('.view-spacer')); })()")
                                        (views:id view) (if keep? "true" "false")))
                              (cons "returnByValue" #t)))))))))))

(test "the elements that stand for the pieces of a long line not drawn stay those as other pieces are drawn"
  (let ([long (buffers:make (buffers:free-name "pieces") (string-append (make-string 20000 #\x) "\nnext\n"))])
    (buffers:with-buffer long (options:set-local! views:wrap-lines #f))
    (layout:switch-to-buffer long)
    (test-browser:wait-for-applied page)
    (check-equal? '(#t #t) (stand-ins v #t))
    (for-each
      (lambda (key)
        (test-browser:press! page key)
        (test-browser:wait-for-applied page)
        (check-equal? (list key '(#t #t)) (list key (stand-ins v #f))))
      '("C-e" "C-a"))
    (layout:switch-to-buffer b)
    (test-browser:wait-for-applied page)))

;; A line longer than a segment is drawn in segments near the view's
;; columns and a gap for the rest, which the page does not draw.
(test "a watch leaves out the undrawn rest of a line longer than a segment until the view reaches it"
  (let* ([long (buffers:make (buffers:free-name "long") (string-append (make-string 1200 #\x) " fox\nnext\n"))]
         [fox (+ (document:line-start (buffers:document long) 1) 1201)])
    (buffers:with-buffer long (options:set-local! views:wrap-lines #f))
    (layout:switch-to-buffer long)
    (test-browser:wait-for-applied page)
    (check (shown? 1))
    (check (not (shown? fox)))
    (buffers:insert! long (document:line-start (buffers:document long) 2) "z")
    (check (not (shown? fox)))
    (test-browser:press! page "C-e")
    (test-runner:wait-until (lambda () (> (column) 0)))
    (test-browser:wait-for-applied page)
    (check (shown? fox))
    (check (not (shown? 1)))
    (layout:switch-to-buffer b)
    (test-browser:wait-for-applied page)
    (check-equal? 0 (column))))

(define scroll-reports '())

(define (scroll-report-count c item)
  (set! scroll-reports (cons item scroll-reports))
  (scroll-report c item))

;; Each report draws its client again, so a fling that reported each
;; step it took would draw at the speed of a round trip.
(test "a hand's sideways scroll reports where it went once it comes to rest, not at each step"
  (let ([view (box (format "#view-~a" (views:id v)))] [before (column)])
    (tables:set! web:input-handlers "view" scroll-report-count)
    (set! scroll-reports '())
    (test-browser:call
      (lambda ()
        (cdp-call (page-session page) "Input.synthesizeScrollGesture"
          `(("x" . ,(inexact (+ (rectangle-x view) (/ (rectangle-width view) 2)))) ("y" . ,(inexact (+ (rectangle-y view) 40)))
            ("xDistance" . -600.0) ("yDistance" . 0.0) ("speed" . 800) ("gestureSourceType" . "mouse")))))
    (test-runner:wait-until (lambda () (exists rest? scroll-reports)))
    (test-browser:wait-for-applied page)
    (check (> (column) before))
    (check-equal? 1 (length (filter rest? scroll-reports)))
    (tables:set! web:input-handlers "view" scroll-report)
    (wheel! -2000)))

(define (wide-box node view) (haml (:div ([style "inline-size: 3000px"]) (views:draw-children view node))))

(buffers:define-kind wide (whole) (draw wide-box))

(define (scroll-left p id)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session p) "Runtime.evaluate"
                      (list (cons "expression" (format "scrollBox(document.getElementById('view-~a')).scrollLeft" id)) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(test "where no line is cut at the left edge, the sideways place is the length scrolled, which a page opened after shows"
  (let ([w (buffers:make (buffers:free-name "wide") (views-test/md:doc '() (views-test/md:para '() "short\n") (wide '() "a table\n")))]
        [settled? #f])
    (buffers:with-buffer w (options:set-local! views:wrap-lines #f))
    (layout:switch-to-buffer w)
    (test-browser:wait-for-applied page)
    (tables:set! web:input-handlers "view"
      (lambda (c item)
        (when (rest? item) (set! settled? #t))
        (scroll-report c item)))
    (let ([view (box (format "#view-~a" (views:id v)))])
      (test-browser:call
        (lambda ()
          (page-wheel! page (make-point (+ (rectangle-x view) (/ (rectangle-width view) 2)) (+ (rectangle-y view) 20)) 777 0))))
    (test-runner:wait-until (lambda () settled?))
    (tables:set! web:input-handlers "view" scroll-report)
    (test-browser:wait-for-applied page)
    (let ([left (scroll-left page (views:id v))] [second (test-browser:open (page-options [width 1000] [height 600]))])
      (views-test/box:install! second)
      (check (> left 100))
      (check-equal? (exact (round (/ left (cell-width)))) (column))
      (test-runner:wait-until (lambda () (< (abs (- left (scroll-left second (views:id v)))) 0.5))))
    (layout:switch-to-buffer b)
    (test-browser:wait-for-applied page)))
