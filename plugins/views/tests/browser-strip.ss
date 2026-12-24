#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (haml) (design-tokens) (views) (layout) (layout-split) (layout-float)
        (buffers) (document) (options) (tables) (web) (keys) (commands) (editing)
        (layout-split-test parts) (views rows) (views-test md) (views-test text) (views-test box) (views-test settled) (views-test pixels))

(call-with-output-file (string-append (getenv "HOME") "/.config/tuna/strip.css")
  (lambda (p)
    ;; The marks of a selected view are drawn over the strip.
    (put-string p ".layout-view { --layout-view-selected-shadow: none; --tuna-focus-width: 0px; }\n")
    (put-string p ".view .heading { font-size: 2em; }\n")
    (put-string p ".test-heading { background: rgb(0, 0, 255); color: rgb(255, 255, 0); }\n")
    (put-string p ".test-tall { display: inline-block; inline-size: 40px; block-size: 70px; background: rgb(0, 160, 0); }\n")
    (put-string p ".test-raised { position: relative; z-index: 1; background: rgb(200, 0, 200); }\n")
    (put-string p "[data-face=\"test-underline\"] { text-decoration: underline 3px rgb(255, 0, 0); }\n"))
  'replace)
(tables:set! web:stylesheets 'strip-test "strip.css")

(define page (test-browser:open (page-options [width 900] [height 600] [color-scheme (color-scheme light)])))

(views-test/box:install! page)
(define (evaluate js) (views-test/settled:evaluate page js))
(evaluate views-test/settled:install-js)

(define (draw-heading node view) (haml (:div.test-heading (document:node-attribute node 'text ""))))
(define (draw-tall node view) (haml (:span.test-tall)))
(define (draw-raised node view) (haml (:div.test-raised (document:node-attribute node 'text ""))))
(buffers:define-kind heading (content atom) (draw draw-heading))
(buffers:define-kind tall (inline) (content atom) (draw draw-tall))
(buffers:define-kind raised (content atom) (draw draw-raised))
(buffers:define-layer above (priority 0))
(buffers:define-layer look (priority 1))

;; Blocks leave no pixel of a row bare, so whatever of a row shows where
;; none should is seen.
(define blocks (make-string 200 #\x2588))

(define (made name wrap?)
  (let ([b (buffers:make (buffers:free-name name) (apply string-append (map (lambda (i) (string-append blocks "\n")) (iota 9))))])
    (buffers:with-buffer b (options:set-local! views:wrap-lines wrap?))
    b))

(define (start b line) (max 1 (document:line-start (buffers:document b) line)))

(define b (made "strip" #f))

(buffers:insert! b (start b 2) (tall '()))
(buffers:add-span! (buffers:layer b above) (start b 3) (start b 3) (list (cons 'before (heading (list (cons 'text blocks))))))
(buffers:add-span! (buffers:layer b above) (start b 4) (start b 4) (list (cons 'before (raised (list (cons 'text blocks))))))
(buffers:add-span! (buffers:layer b look) (start b 5) (+ (start b 5) 100) '((face . "test-underline")))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(views:set-point! v (start b 7))
(views:set-mark! v (+ (start b 7) 50))

(define (settle! view) (views-test/settled:settle! page (views:id view)))

(define (view-js view expression)
  (evaluate (format "(() => { const view = document.getElementById('view-~a'); return ~a; })()" (views:id view) expression)))

(define (scroll-to! view left)
  (view-js view (format "(scrollBox(view).scrollLeft = ~a, true)" left))
  (settle! view)
  (check-equal? left (view-js view "Math.round(scrollBox(view).scrollLeft)")))

;; A popup's corners are round, and show what is under it.
(define corner 0)

(define (edges view) (vector->list (view-js view (format "(() => { const r = scrollBox(view).getBoundingClientRect(); return [r.left, r.top + ~a, r.left + scrollBox(view).clientWidth, r.top + scrollBox(view).clientHeight - ~a]; })()" corner corner))))

(define (strip-size view) (view-js view "parseFloat(getComputedStyle(scrollBox(view)).paddingInlineStart)"))

(define (take!) (views-test/pixels:take! page))

(define (strip-colours view)
  (let-values ([(left top right bottom) (apply values (edges view))])
    (views-test/pixels:colours page left top (+ left (strip-size view)) bottom)))

(define (text-colours view)
  (let-values ([(left top right bottom) (apply values (edges view))])
    (views-test/pixels:colours page (+ left (strip-size view)) top right bottom)))

(define (ground view)
  (let-values ([(left top right bottom) (apply values (edges view))])
    (let ([colours (views-test/pixels:colours page left (- bottom 40) (- right 40) bottom)])
      (check-equal? (list (car colours)) colours)
      (car colours))))

(define (check-strip view offsets)
  (for-each
    (lambda (left)
      (scroll-to! view left)
      (take!)
      (check (> (length (text-colours view)) 2))
      (check-equal? (list (ground view)) (strip-colours view)))
    offsets))

(define offsets '(0 1 7 30 60 700))

(test "scrolled sideways, nothing a line holds shows left of where the text starts, beside plain rows, a tall one, one under a heading, one under what stands above the rest, an underline, a region and a caret, or below the last line, and the strip there has the colour below the text"
  (settle! v)
  (check-equal? 8 (strip-size v))
  (check-strip v offsets))

(test "one element hides the text: without it the text shows there"
  (view-js v "(view.shadowRoot.getElementById('strip').style.visibility = 'hidden', true)")
  (take!)
  (check (> (length (strip-colours v)) 1))
  (view-js v "(view.shadowRoot.getElementById('strip').style.visibility = '', true)")
  (take!)
  (check-equal? 1 (length (strip-colours v))))

(test "in the dark, under forced colours and at each text scale the strip is as clean"
  (views-test/pixels:emulate! page 'dark #f)
  (check-strip v '(30))
  (check (< (apply + (ground v)) 200))
  (views-test/pixels:emulate! page 'light #t)
  (check-strip v '(30))
  (views-test/pixels:emulate! page 'light #f)
  (for-each
    (lambda (scale)
      (views:set-text-scale! b scale)
      (settle! v)
      (check-strip v '(30)))
    '(3 -3 #f)))

(define (column! source name width) (tables:set! views:gutter-sources source (views:gutter-column 10 name width)))

(define (each-line view first last datum)
  (let* ([doc (buffers:document (views:buffer view))])
    (map (lambda (i) (list (document:line-start doc (+ (document:line doc first) i)) datum))
         (iota (+ 1 (- (document:line doc last) (document:line doc first)))))))

(define (first-column view c start end) (and (eq? (views:buffer view) b) (each-line view start end "88")))
(define (second-column view c start end) (and (eq? (views:buffer view) b) (each-line view start end "8")))

(define (ch view) (view-js view "parseFloat(getComputedStyle(view.shadowRoot.getElementById('cell')).inlineSize)"))

(define (without-columns!)
  (for-each (lambda (s) (tables:remove! views:gutter-sources s)) (list first-column second-column))
  (settle! v))

(test "a column stands in the strip with two characters' width between it and the text at any sideways scroll, and nothing in that gap"
  (column! first-column "first" 3)
  (column! second-column "second" 1)
  (settle! v)
  (check (< (abs (- (strip-size v) (+ 8 (* 6 (ch v))))) 0.5))
  (for-each
    (lambda (left)
      (scroll-to! v left)
      (take!)
      (let-values ([(x top right bottom) (apply values (edges v))])
        (let ([edge (+ x (strip-size v))])
          (check-equal? (list (ground v)) (views-test/pixels:colours page (- edge (* 2 (ch v))) top edge bottom))
          (check (> (length (views-test/pixels:colours page x top (- edge (* 2 (ch v))) bottom)) 2)))))
    offsets)
  (without-columns!))

(define (text-left view line)
  (view-js view (format "(() => { const line = view.querySelectorAll('.line')[~a]; const walk = document.createTreeWalker(line, NodeFilter.SHOW_TEXT); let t = walk.nextNode(); while (t.parentElement.closest('.view-gutter, .datum') !== null) t = walk.nextNode(); const r = document.createRange(); r.selectNodeContents(t); return r.getClientRects()[0].left; })()" (- line 1))))

(test "a column of no width moves no text, and its cell is the gap before the text, beside the whole of its line"
  (scroll-to! v 0)
  (let ([before (list (strip-size v) (text-left v 1) (text-left v 8))])
    (column! first-column "first" 0)
    (settle! v)
    (check-equal? before (list (strip-size v) (text-left v 1) (text-left v 8)))
    (check-equal? '#(#t #t)
      (view-js v (string-append
                   "[...view.querySelectorAll('.line')].slice(1, 3).map((line) => { const [l, c, s] = [line, line.querySelector('.view-gutter-cell'), scrollBox(view)].map((e) => e.getBoundingClientRect());"
                   " return l.height > 25 && Math.abs(c.top - l.top) < 0.1 && Math.abs(c.bottom - l.bottom) < 0.1 && Math.abs(c.left - s.left) < 0.1 && Math.abs(c.right - l.left) < 0.1; })"))))
  (without-columns!))

(test "beside a line in a larger font the columns are as wide as beside the others"
  (let ([sized (buffers:make (buffers:free-name "sized") (views-test/md:doc '() (views-test/md:heading '() "large\n") (views-test/md:para '() "plain\n")))])
    (define (cells view c start end) (and (eq? (views:buffer view) sized) (each-line view start end "8")))
    (tables:set! views:gutter-sources cells (views:gutter-column 10 "cells" 3))
    (layout:switch-to-buffer sized)
    (settle! v)
    (let ([boxes (map vector->list
                      (vector->list (view-js v "[...view.querySelectorAll('.view-gutter-cell')].slice(0, 2).map((c) => { const r = c.getBoundingClientRect(); return [r.left, r.width]; })")))])
      (check (> (view-js v "view.querySelector('.line').getBoundingClientRect().height / view.querySelectorAll('.line')[1].getBoundingClientRect().height") 1))
      (check-equal? (car boxes) (cadr boxes))
      (check (< (abs (- (* 3 (ch v)) (cadr (car boxes)))) 0.1)))
    (tables:remove! views:gutter-sources cells)
    (layout:switch-to-buffer b)
    (settle! v)))

(define (draw-indented node view) (haml (:div ([style "padding-inline-start: 90px"]) (views:draw-children view node))))
(buffers:define-kind indented (content nodes) (draw draw-indented))

(test "a line set in from the others has its cells, in a column and in the gap, where the others have theirs, at any sideways scroll"
  (let ([deep (buffers:make (buffers:free-name "deep")
                (views-test/md:doc '() (views-test/md:para '() blocks "\n") (indented '() (views-test/md:para '() blocks "\n"))))])
    (define (in-column view c start end) (and (eq? (views:buffer view) deep) (each-line view start end "8")))
    (define (in-gap view c start end) (and (eq? (views:buffer view) deep) (each-line view start end "")))
    (buffers:with-buffer deep (options:set-local! views:wrap-lines #f))
    (tables:set! views:gutter-sources in-column (views:gutter-column 10 "in-column" 3))
    (tables:set! views:gutter-sources in-gap (views:gutter-column 20 "in-gap" 0))
    (layout:switch-to-buffer deep)
    (settle! v)
    (for-each
      (lambda (left)
        (scroll-to! v left)
        (let ([places (map vector->list
                           (vector->list
                             (view-js v (string-append
                                          "[...view.querySelectorAll('.line')].slice(0, 2).map((line) => ['in-column', 'in-gap'].map((n) =>"
                                          " Math.round(line.querySelector(`[data-gutter=${n}]`).getBoundingClientRect().left - scrollBox(view).getBoundingClientRect().left)))"))))])
          (check-equal? (list 8 (exact (round (+ 8 (* 3 (ch v)))))) (car places))
          (check-equal? (car places) (cadr places))))
      '(0 60 700))
    (tables:remove! views:gutter-sources in-column)
    (tables:remove! views:gutter-sources in-gap)
    (layout:switch-to-buffer b)
    (settle! v)))

(define hit #f)
(commands:define-command (note-hit) "Notes a click on the text's keymap." (set! hit #t))
(tables:define-table hidden-keys "Keys of text a test hides.")
(keys:bind! hidden-keys "<mouse-1>" note-hit)
(keys:bind! hidden-keys "<down-mouse-1>" keys:ignore)
(buffers:define-layer hidden (keymap hidden-keys))

(define (click-at! x y)
  (test-browser:call
    (lambda ()
      (for-each
        (lambda (type buttons)
          (cdp-call (page-session page) "Input.dispatchMouseEvent"
            (list (cons "type" type) (cons "x" (inexact x)) (cons "y" (inexact y)) (cons "button" "left")
                  (cons "buttons" buttons) (cons "clickCount" 1))))
        '("mousePressed" "mouseReleased") '(1 0))))
  (settle! v))

(define (line-middle view line)
  (view-js view (format "(() => { const r = view.querySelectorAll('.line')[~a].getBoundingClientRect(); return r.bottom - 10; })()" (- line 1))))

(test "a press on the strip where no cell is does nothing to the text hidden under it: it is a click at its line's start, beside a heading above the line too"
  (views:set-mark! v #f)
  (buffers:add-span! (buffers:layer b hidden) (start b 3) (+ (start b 3) 150) '())
  (scroll-to! v 60)
  (let-values ([(left top right bottom) (apply values (edges v))])
    (for-each
      (lambda (line)
        (views:set-point! v (+ (start b 9) 20))
        (settle! v)
        (scroll-to! v 60)
        (click-at! (+ left 4) (line-middle v line))
        (check-equal? (start b line) (views:point v)))
      '(1 2 3 8))
    (check (not hit))
    (scroll-to! v 60)
    (click-at! (+ left 40) (line-middle v 3))
    (check hit)))

(define (caret-x view)
  (- (rectangle-x (test-browser:call (lambda () (views-test/box:caret page (views:id view))))) (car (edges view))))

(test "a cursor a hand left under a wide strip comes back clear of it, in a view little wider than the strip"
  (column! first-column "first" 12)
  (views-test/pixels:resize! page 260 500 1)
  (views:set-point! v (+ (start b 8) 1))
  (settle! v)
  (scroll-to! v 300)
  (check (< (caret-x v) 0))
  (test-browser:press! page "C-f")
  (settle! v)
  (check (> (strip-size v) 100))
  (check (<= (strip-size v) (caret-x v) (- (caddr (edges v)) (car (edges v)))))
  (scroll-to! v 45)
  (take!)
  (let-values ([(x top right bottom) (apply values (edges v))])
    (check-equal? (list (ground v)) (views-test/pixels:colours page (+ x 8 (* 12 (ch v))) top (+ x (strip-size v)) bottom)))
  (views-test/pixels:resize! page 900 600 1)
  (without-columns!))

(define (show-parts! part)
  (layout-split-test/parts:set-parts! part)
  (layout:select! v)
  (settle! v))

(define (check-popup shown)
  (set! corner 12)
  (for-each
    (lambda (scheme)
      (views-test/pixels:emulate! page scheme #f)
      (check-strip shown '(0 30 300))
      (when (eq? scheme 'dark)
        (let ([raised (ground shown)])
          (check (not (equal? raised (ground v)))))))
    '(light dark))
  (set! corner 0)
  (views-test/pixels:emulate! page 'light #f))

(test "a wide strip is at the view's edge in the frame a scroll to the end paints, before the page's script has run"
  (column! first-column "first" 20)
  (views-test/pixels:resize! page 260 500 1)
  (settle! v)
  (check (> (* 2 (strip-size v)) 300))
  (scroll-to! v 0)
  (let ([at (vector->list
              (view-js v (string-append
                           "(() => { const s = scrollBox(view); s.scrollLeft = 1e6;"
                           " const at = [s.scrollLeft, view.shadowRoot.getElementById('strip').getBoundingClientRect().left - s.getBoundingClientRect().left];"
                           " s.scrollLeft = 0; return at; })()")))])
    (check (> (car at) 1000))
    (check-equal? 0 (cadr at)))
  (views-test/pixels:resize! page 900 600 1)
  (without-columns!))

(test "a popup's strip has the popup's colour, in the light and in the dark, where it is not the view's under it"
  (scroll-to! v 0)
  (let ([popup (made "popup" #f)])
    (let ([floated (views:make popup)])
      (show-parts! (layout-float:container '() (layout-split-test/parts:atom v)
                     (layout-split-test/parts:atom floated '(place box 1/2 0) '(width columns 40) '(height lines 14))))
      (check-equal? 8 (strip-size floated))
      (check-popup floated)
      (show-parts! (layout-split-test/parts:atom v)))
    (let ([spaced (lambda (view c start end) (and (eq? (views:buffer view) popup) '()))]
          [shown (layout-float:show-at! v (start b 1) popup '(columns 40) '(lines 14))])
      (tables:set! views:gutter-sources spaced (views:gutter-column 10 "spaced" 3))
      (settle! shown)
      (check (> (strip-size shown) 30))
      (check-popup shown)
      (tables:remove! views:gutter-sources spaced)
      (layout-float:close! shown)
      (settle! v))))

(test "a view drawn in another's lines has a strip and a gutter of its own, and slides under the outer one's"
  (let* ([inner (views:make (made "inner" #f))] [outer (made "outer" #f)])
    (define (numbered view c start end) (and (eq? (views:buffer view) outer) (each-line view start end "8")))
    (buffers:insert! outer (start outer 3)
      (views:view (list (cons 'view (views:id inner)) (cons 'buffer (buffers:name (views:buffer inner))))))
    (tables:set! views:gutter-sources numbered (views:gutter-column 10 "numbered" 3))
    (layout:switch-to-buffer outer)
    (settle! v)
    (settle! inner)
    (check-equal? 8 (strip-size inner))
    (scroll-to! inner 30)
    (scroll-to! v 30)
    (take!)
    (let-values ([(x top right bottom) (apply values (edges v))])
      (let ([edge (+ x (strip-size v))])
        (check-equal? (list (ground v)) (views-test/pixels:colours page (- edge (* 2 (ch v))) top edge bottom))))
    (let-values ([(x top right bottom) (apply values (edges inner))])
      (check-equal? (list (ground v)) (views-test/pixels:colours page x top (+ x 8) bottom)))
    (tables:remove! views:gutter-sources numbered)
    (layout:switch-to-buffer b)
    (settle! v)))

(test "beside another view, the view on the right has its own strip, nothing of it shows in the left one's, and the divider over its edge takes the pointer"
  (let ([right (views:make b)])
    (show-parts! (layout-split:container '((direction . row)) (layout-split-test/parts:atom v) (layout-split-test/parts:atom right)))
    (settle! right)
    (check-strip right '(30 60))
    (check-equal? 1 (length (strip-colours v)))
    (check-equal? #t (evaluate (format "document.elementFromPoint(~a, 200).matches('.split-divider')" (+ (car (edges right)) 1))))
    (show-parts! (layout-split-test/parts:atom v))))

(define (gapped view c first last) (each-line view first last "88"))

(test "a command that goes to a row of the window finds the same place with cells in the gap: a row inside a line that wraps, or an empty line"
  (for-each
    (lambda (text)
      (let ([w (buffers:make (buffers:free-name "rows") text)])
        (buffers:with-buffer w (options:set-local! views:wrap-lines #t))
        (layout:switch-to-buffer w)
        (settle! v)
        ;; Pressed again at once, M-r goes to another row.
        (test-browser:press! page "C-a M-r")
        (settle! v)
        (let ([place (views:point v)])
          (check (> place 10))
          (views:set-point! v 1)
          (tables:set! views:gutter-sources gapped (views:gutter-column 10 "gapped" 0))
          (settle! v)
          (test-browser:press! page "C-a M-r")
          (settle! v)
          (check-equal? place (views:point v))
          (tables:remove! views:gutter-sources gapped))))
    (list (make-string 5000 #\x) (make-string 200 #\newline)))
  (layout:switch-to-buffer b)
  (settle! v))

(test "in an island with a colour of its own the strip has that colour"
  (evaluate "(document.body.style.setProperty('--layout-split-island-background', 'rgb(250, 240, 200)'), true)")
  (let ([other (views:make b)])
    (layout-split-test/parts:set-screen!
      (layout-split:container '((direction . row))
        (layout-split-test/parts:yours (layout-split-test/parts:atom v)) (layout:region '() (layout-split-test/parts:atom other))))
    (layout:select! v)
    (settle! v)
    (set! corner 12)
    (check-strip v '(30))
    (check-equal? '(250 240 200) (ground v))
    (set! corner 0)
    (evaluate "(document.body.style.removeProperty('--layout-split-island-background'), true)")
    (layout-split-test/parts:set-screen! (layout-split-test/parts:yours (layout-split-test/parts:atom v)))
    (layout:select! v)
    (settle! v)))

(test "where lines wrap, a cell in the gap is as tall as all its line's rows, a line longer than a piece too, and the text starts where it does without one"
  (let ([w (made "wrapped" #t)])
    (define (bars view c first last) (and (eq? (views:buffer view) w) (each-line view first last "")))
    (buffers:insert! w (start w 2) (make-string (+ wrap-whole-length 1500) #\x))
    (views-test/pixels:resize! page 390 600 1)
    (layout:switch-to-buffer w)
    (settle! v)
    (let ([before (list (strip-size v) (text-left v 1))])
      (tables:set! views:gutter-sources bars (views:gutter-column 10 "bars" 0))
      (settle! v)
      (check-equal? before (list (strip-size v) (text-left v 1)))
      (check-equal? '#(#t #t)
        (view-js v (string-append
                     "[...view.querySelectorAll('.line')].slice(0, 2).map((line) => { const [l, c] = [line, line.querySelector('.view-gutter-cell')].map((e) => e.getBoundingClientRect());"
                     " return l.height > 60 && Math.abs(c.top - l.top) < 0.1 && Math.abs(c.bottom - l.bottom) < 0.1; })")))
      (tables:remove! views:gutter-sources bars)
      (views-test/pixels:resize! page 900 600 1))))
