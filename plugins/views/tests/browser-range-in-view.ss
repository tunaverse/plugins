#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (haml) (views) (layout) (buffers) (document) (options) (tables) (keys) (commands) (editing)
        (views-test box) (views-test settled))

;; A table as lines of text: a value and a tab for each cell, laid out by
;; a stylesheet.
(define columns 30)

(define (draw-table node view) (haml (:div.test-table (views:draw-children view node))))
(define (draw-row node view) (views:draw-element view node "div" '(("class" . "test-row"))))

(buffers:define-kind table (content nodes) (draw draw-table))
(buffers:define-kind row (whole) (draw draw-row))

(define (cell-text i c) (format "~a.~a" i c))

(define b
  (buffers:make "table"
    (apply table '()
      (map (lambda (i) (row '() (string-append (apply string-append (map (lambda (c) (string-append (cell-text i c) "\t")) (iota columns))) "\n")))
           (iota 40)))))

(define v (layout:selected-view))

(define (row-start i) (+ (if (= i 0) 0 (document:line-start (buffers:document b) (+ i 1))) 2))

(define (cell-range i c)
  (let loop ([k 0] [p (row-start i)])
    (let ([end (+ p (string-length (cell-text i k)) 1)]) (if (= k c) (cons p end) (loop (+ k 1) end)))))

(define frozen 0)

(define (cells view client start end)
  (if (eq? (views:buffer view) b)
      (let ([doc (buffers:document b)])
        (apply append
          (map (lambda (i)
                 (map (lambda (c) (let ([r (cell-range i c)]) (list (car r) (cdr r) (list (cons 'test-cell (cons c (< c frozen)))))))
                      (iota columns)))
               (let ([first (- (document:line doc start) 1)] [last (min 39 (- (document:line doc end) 1))]) (map (lambda (k) (+ first k)) (iota (+ 1 (- last first))))))))
      '()))

(tables:define-table no-keys "Binds nothing.")

(define (cell-attributes cell)
  (list (cons "class" (if (cdr cell) "test-cell test-frozen" "test-cell"))
        (cons "style" (format "--test-column: ~a" (car cell)))
        (cons "data-tuna-at" (views:keymap-mark no-keys (number->string (car cell))))))

(tables:set! views:span-sources cells -inf.0)
(tables:set! views:span-properties 'test-cell cell-attributes)

(define at '(0 . 0))

(define (range view) (and (eq? (views:buffer view) b) (cell-range (car at) (cdr at))))

(buffers:with-buffer b
  (options:set-local! views:wrap-lines #f views:range-in-view range views:sideways-margin 0 views:cursor-visible #f))

(layout:switch-to-buffer b)

(define page (test-browser:open (page-options [width 1000] [height 500] [color-scheme (color-scheme light)])))

(define (js text) (views-test/settled:evaluate page text))

(js views-test/settled:install-js)
(views-test/box:install! page)

;; Columns are 100 px wide, and the first two may stay at the start.
(js (string-append
      "(() => { const s = new CSSStyleSheet(); s.replaceSync(`"
      ".test-row > .line { display: grid; grid-template-columns: repeat(30, 100px); inline-size: max-content; }"
      ".test-cell { grid-row: 1; grid-column: calc(var(--test-column) + 1); box-sizing: border-box; padding-inline: 20px; min-inline-size: 0; overflow: hidden; tab-size: 0; }"
      ".test-frozen { position: sticky; inset-inline-start: calc(var(--test-column) * 100px); z-index: 1; background: white; }"
      "`); document.adoptedStyleSheets = [...document.adoptedStyleSheets, s]; return true; })()"))

(define (settle!) (views-test/settled:settle! page (views:id v)))

(define (go! i c)
  (set! at (cons i c))
  (views:set-point! v (car (cell-range i c)))
  (settle!))

(define (edges)
  (vector->list
    (js (format (string-append
                  "(() => { const v = document.getElementById('view-~a'), s = scrollBox(v), o = s.getBoundingClientRect().left + s.clientLeft, pad = parseFloat(getComputedStyle(s).paddingLeft);"
                  " const c = [...[...v.querySelectorAll('.test-row')][~a].querySelectorAll('.test-cell')][~a].getBoundingClientRect();"
                  " return [c.left - o - pad, c.right - o - pad, s.clientWidth - pad, s.scrollLeft].map((x) => Math.round(x)); })()")
                (views:id v) (car at) (cdr at)))))

(define left car)
(define right cadr)
(define width caddr)
(define scrolled cadddr)

(test "a view follows point to the whole cell its range names, padding and all, by the least move, though no cursor is drawn"
  (go! 1 2)
  (check-equal? 0 (scrolled (edges)))
  (go! 1 12)
  (let ([e (edges)])
    (check (> (scrolled e) 0))
    (check (<= (abs (- (right e) (width e))) 12)))
  (let ([before (scrolled (edges))])
    (go! 1 10)
    (check-equal? before (scrolled (edges))))
  (go! 1 29)
  (go! 1 14)
  (check-equal? 0 (left (edges))))

(test "what views:covered-columns says covers the start of the text is kept clear of the range, however much of the view it is"
  (set! frozen 2)
  (let ([cell (js "parseFloat(getComputedStyle(document.querySelector('.view').shadowRoot.getElementById('cell')).inlineSize)")])
    (buffers:with-buffer b (options:set-local! views:covered-columns (/ 200 (inexact cell))))
    (go! 1 29)
    (go! 1 14)
    (check (<= 199 (left (edges)) 201))
    (buffers:with-buffer b (options:set-local! views:covered-columns (/ 600 (inexact cell))))
    (go! 1 29)
    (go! 1 13)
    (check (<= 599 (left (edges)) 601))
    (buffers:with-buffer b (options:set-local! views:covered-columns (/ 200 (inexact cell))))))

(test "a cell that stays in its place as the view scrolls leaves the view where it is, at every command"
  (go! 1 20)
  (let ([before (scrolled (edges))])
    (check (> before 0))
    (for-each (lambda (i) (go! i 1) (check-equal? (list i before) (list i (scrolled (edges))))) '(1 2 3))
    (go! 3 0)
    (check-equal? before (scrolled (edges)))))

;; An input method composes, and a browser scrolls into view when a key
;; is typed, where the browser's own selection is.
(test "the browser's selection is in the cell point is at the start of, not at the end of the one before"
  (set! frozen 0)
  (go! 2 6)
  (check-equal? "2.6\t"
    (js "(() => { const s = document.getSelection(); return s.anchorNode.parentElement.closest('.test-cell').textContent; })()")))

(test "of a cell wider than the view the end point is at is shown, from either side"
  (js "(() => { const s = new CSSStyleSheet(); s.replaceSync(`.test-row > .line { grid-template-columns: repeat(10, 100px) 1500px repeat(19, 100px); }`); document.adoptedStyleSheets = [...document.adoptedStyleSheets, s]; return true; })()")
  (go! 1 9)
  (go! 1 10)
  (check (<= 0 (left (edges)) (width (edges))))
  (go! 1 12)
  (go! 1 10)
  (check (<= 0 (+ 20 (left (edges))) (width (edges))))
  (js "document.adoptedStyleSheets = document.adoptedStyleSheets.slice(0, -1), true"))

(define clicked '())

(commands:define-command (note-click [event (keys:command-event)])
  "Notes the part and the line clicked."
  (let ([posn (keys:event-start event)])
    (set! clicked (list (views:posn-part posn) (- (document:line (buffers:document b) (views:posn-point posn)) 1)))))

(keys:bind! keys:global "<down-mouse-1>" note-click)
(keys:bind! keys:global "<mouse-1>" keys:ignore)

;; The text of a cell ends well before the cell does, and a place in the
;; text is found by the text nearest the point.
(test "a click names the cell it is in by the mark on the cell, wherever in the cell it is"
  (go! 0 2)
  (for-each
    (lambda (share)
      (let ([r (js (format "(() => { const r = [...document.querySelectorAll('.test-row')][4].querySelectorAll('.test-cell')[5].getBoundingClientRect(); return [r.left + ~a * r.width, r.top + r.height / 2]; })()" share))])
        (set! clicked '())
        (test-browser:call
          (lambda ()
            (for-each
              (lambda (type)
                (cdp-call (page-session page) "Input.dispatchMouseEvent"
                  (list (cons "type" type) (cons "x" (inexact (vector-ref r 0))) (cons "y" (inexact (vector-ref r 1)))
                        (cons "button" "left") (cons "buttons" 1) (cons "clickCount" 1))))
              '("mousePressed" "mouseReleased"))))
        (test-runner:wait-until (lambda () (pair? clicked)))
        (check-equal? (list share '("5" 4)) (list share clicked))))
    '(0.05 0.5 0.95)))
