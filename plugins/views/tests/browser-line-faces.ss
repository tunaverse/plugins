#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (design-tokens) (ui) (faces) (views) (layout) (buffers) (document) (editing)
        (options) (views-test settled) (views-test box) (views-test reader) (views-test carets))

(define page (test-browser:open (page-options [width 1100] [height 700]) views-test/reader:script))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define width 50)

(define (words n) (apply string-append (map (lambda (i) (string-append "word" (number->string (mod i 10)) " ")) (iota n))))

(define intro (string-append "A paragraph of prose. " (words 30) "\n"))
(define item (string-append "- " (words 25) "\n"))
(define code "```\n(define (f x)\n\n  x)\n```\n")
(define quoted (string-append "> " (words 25) "\n> (inside the quote)\n"))
(define tail (apply string-append (map (lambda (i) (format "line ~a of the rest\n" i)) (iota 80))))

(define text (string-append intro "\n" item "\n" code "\n" quoted "\n" tail))

(buffers:define-layer blocks)

(define b (buffers:make (buffers:free-name "prose") text))

(define (position part)
  (let loop ([p 0])
    (if (equal? part (buffers:text-between (buffers:document b) p (+ p (string-length part)))) p (loop (+ p 1)))))

(define (span! part . value)
  (let ([p (position part)])
    (buffers:add-span! (buffers:layer b blocks) p (+ p (string-length part)) value)))

(span! item '(wrap-indent . 2))
(span! "- " `(face . ,faces:fixed-pitch))
(span! code `(line-face . ,faces:markup.raw.block))
(span! quoted `(line-face . ,faces:markup.quote) '(wrap-indent . 2))
(span! "> " `(face . ,faces:fixed-pitch))
(span! "> (inside the quote)\n" `(line-face . ,faces:markup.raw.block))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(views:set-option! v views:text-face faces:variable-pitch)
(views:set-option! v views:text-width width)

(define (settle!)
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id v)))

(settle!)

(define (view-js js) (evaluate (format "(() => { const view = document.getElementById('view-~a'); const lines = [...view.querySelectorAll('.view-lines[data-face] .line')]; return ~a; })()" (views:id v) js)))

(define (line-number part) (document:line (buffers:document b) (position part)))

(define (untrue) (views-test/carets:untrue page v (views-test/reader:plain b)))

(define (press! keys)
  (test-browser:press! page keys)
  (settle!))

(define (go! p)
  (views:set-point! v p)
  (settle!))

;; The primary cursor's caret, left, top and height.
(define (caret)
  (let ([r (test-browser:call (lambda () (views-test/box:caret page (views:id v))))])
    (list (rectangle-x r) (rectangle-y r) (rectangle-height r))))

(define (point-line) (document:line (buffers:document b) (views:point v)))

(define (line-start line) (document:line-start (buffers:document b) line))

(define (near? a b) (< (abs (- a b)) 1.5))

(define (rect index)
  (vector->list (view-js (format "(() => { const r = lines[~a].getBoundingClientRect(); return [r.left, r.right, r.top, r.bottom]; })()" index))))

;; Where the rows of text of line INDEX start, one for each row, from the
;; characters' own boxes.
(define (row-starts index)
  (vector->list
    (view-js (format (string-append
                       "(() => { const rows = []; const walk = document.createTreeWalker(lines[~a], NodeFilter.SHOW_TEXT);"
                       " const range = document.createRange();"
                       " for (let t = walk.nextNode(); t !== null; t = walk.nextNode()) for (let i = 0; i < t.data.length; i++) {"
                       "   range.setStart(t, i); range.setEnd(t, i + 1); const r = range.getClientRects()[0]; if (!r || r.width === 0) continue;"
                       "   if (!rows.some((w) => Math.abs(w[0] - r.top) < 4)) rows.push([r.top, r.left]); }"
                       " return rows.map((w) => w[1]); })()")
               index))))

(define (computed selector property)
  (view-js (format "getComputedStyle(view.querySelector('~a')).~a" selector property)))

;; A button pressed and released at a point of the page.
(define (click-at! x y)
  (test-browser:call
    (lambda ()
      (for-each
        (lambda (type buttons)
          (cdp-call (page-session page) "Input.dispatchMouseEvent"
            (list (cons "type" type) (cons "x" (inexact x)) (cons "y" (inexact y)) (cons "button" "left") (cons "buttons" buttons) (cons "clickCount" 1))))
        '("mousePressed" "mouseReleased") '(1 0))))
  (settle!))

(define (column)
  (view-js "parseFloat(getComputedStyle(view.shadowRoot.getElementById('cell')).inlineSize)"))

(define (family element) (computed element "fontFamily"))

;; The text's box: the lines' element without its padding.
(define (text-box)
  (vector->list
    (view-js (string-append
               "(() => { const e = view.querySelector('.view-lines[data-face]'); const r = e.getBoundingClientRect(); const c = getComputedStyle(e);"
               " return [r.left + parseFloat(c.paddingLeft), r.right - parseFloat(c.paddingRight), r.left, r.right]; })()"))))

(define (line-index part) (- (line-number part) 1))

(test "the view's text is in the reading font with the prose line height, and a span in fixed-pitch is in the code font"
  (let ([code-family (view-js "getComputedStyle(view).fontFamily")])
    (check (not (equal? code-family (family ".view-lines[data-face]"))))
    (check-equal? code-family (family "[data-face=\"fixed-pitch\"]"))
    (check (near? (view-js "parseFloat(getComputedStyle(lines[0]).lineHeight)")
                  (* 1.6 (view-js "parseFloat(getComputedStyle(lines[0]).fontSize)"))))))

(test "the text is as wide as its columns, centred in the view, and takes the view's width where that is narrower"
  (let ([box (text-box)])
    (check (near? (* width (column)) (- (cadr box) (car box))))
    (check (near? (- (car box) (caddr box)) (- (cadddr box) (cadr box))))
    (check (> (- (car box) (caddr box)) 50)))
  (views:set-option! v views:text-width 500)
  (settle!)
  (let ([box (text-box)])
    (check (near? (car box) (caddr box)))
    (check (near? (cadr box) (cadddr box))))
  (views:set-option! v views:text-width width)
  (settle!))

(test "a code block's lines, its empty one too, have one background from one edge of the text to the other with no gap, and a quote's lines a bar at their start"
  (let ([first (line-index "```\n(def")] [box (text-box)])
    (let ([rects (map (lambda (i) (rect (+ first i))) (iota 5))])
      (check (for-all (lambda (r) (and (near? (car r) (car box)) (near? (cadr r) (cadr box)))) rects))
      (check (for-all (lambda (a b) (near? (cadddr a) (caddr b))) (list-head rects 4) (cdr rects))))
    (let ([backgrounds (map (lambda (i) (view-js (format "getComputedStyle(lines[~a]).backgroundColor" (+ first i)))) (iota 5))])
      (check (not (equal? "rgba(0, 0, 0, 0)" (car backgrounds))))
      (check (for-all (lambda (c) (equal? c (car backgrounds))) backgrounds))))
  (let ([first (line-index quoted)])
    (let ([bars (map (lambda (i) (view-js (format "parseFloat(getComputedStyle(lines[~a]).borderLeftWidth)" (+ first i)))) (iota 2))])
      (check (for-all (lambda (w) (> w 0)) bars))
      (check (near? (cadddr (rect first)) (caddr (rect (+ first 1))))))))

(test "a wrapped line with a hanging indent starts its later rows under the text after its marker, in a quote past the bar too"
  (for-each
    (lambda (part)
      (let* ([index (line-index part)] [starts (row-starts index)]
             [after (view-js (format (string-append
                                       "(() => { const span = lines[~a].querySelector('[data-face=\"fixed-pitch\"]');"
                                       " return span.getBoundingClientRect().right; })()") index))])
        (check (> (length starts) 1))
        (check (for-all (lambda (x) (near? x after)) (cdr starts)))))
    (list item quoted)))

(test "Down and Up go a row of text at a time through prose, a list item, a code block and a quote, with the caret where the cursor is"
  (go! (line-start 1))
  (let loop ([n 0] [tops (list (cadr (caret)))])
    (if (< n 22)
        (begin
          (press! "<down>")
          (check-equal? '() (untrue))
          (loop (+ n 1) (cons (cadr (caret)) tops)))
        (let ([tops (reverse tops)])
          (check (for-all (lambda (a b) (< 10 (- b a) 40)) (list-head tops 22) (cdr tops))))))
  (let ([p (views:point v)])
    (press! "<up>")
    (press! "<down>")
    (check-equal? p (views:point v))
    (check-equal? '() (untrue))))

(test "Home and End go to the start and the end of a line that wraps, with the caret at each"
  (let ([line (line-number item)])
    (go! (+ (line-start line) 60))
    (press! "<end>")
    (check-equal? (- (line-start (+ line 1)) 1) (views:point v))
    (check-equal? '() (untrue))
    (press! "<home>")
    (check-equal? (line-start line) (views:point v))
    (check-equal? '() (untrue))
    (check (near? (car (caret)) (car (text-box))))))

(test "a click beside the text is at its line's start or end, and one on a line's text is at that place"
  (let* ([line (line-number "  x)")] [r (rect (- line 1))] [y (/ (+ (caddr r) (cadddr r)) 2)] [box (text-box)])
    (click-at! (- (car box) 30) y)
    (check-equal? (line-start line) (views:point v))
    (click-at! (+ (cadr box) 30) y)
    (check-equal? (- (line-start (+ line 1)) 1) (views:point v))
    (check-equal? '() (untrue)))
  (let* ([line (line-number item)] [r (rect (- line 1))] [box (text-box)])
    (click-at! (+ (car box) 1) (- (cadddr r) 5))
    (check-equal? line (point-line))
    (check (> (views:point v) (+ (line-start line) 2)))
    (check-equal? '() (untrue))))

(test "the region over a code block's empty line is coloured there and past every line's end it goes on through"
  (let ([line (line-number "(define")])
    (go! (line-start line))
    (views:set-mark! v (line-start line))
    (press! "C-n C-n C-n")
    (check-equal? (line-start (+ line 3)) (views:point v))
    (check-equal? '() (untrue))
    (check-equal? 3 (view-js "view.shadowRoot.querySelectorAll('#ends > i:not([hidden])').length"))
    (check (> (view-js "[...CSS.highlights.get('views-region')].length") 0))
    (views:set-mark! v #f)
    (settle!)))

(test "a view scrolls through the lines with the caret in view, to the end and back"
  (define (in-view?)
    (view-js "(() => { const c = caretOf(view).getBoundingClientRect(); const a = view.getBoundingClientRect(); return c.top >= a.top - 1.5 && c.bottom <= a.bottom + 1.5; })()"))
  (go! (line-start 1))
  (press! "C-v")
  (check (> (point-line) 5))
  (check (in-view?))
  (check-equal? '() (untrue))
  (press! "M->")
  (check (in-view?))
  (check-equal? '() (untrue))
  (press! "M-<")
  (check (in-view?))
  (check-equal? 1 (point-line))
  (check-equal? '() (untrue)))

(define (numbers view c start end)
  (let ([doc (buffers:document b)])
    (let loop ([line (document:line doc start)] [acc '()])
      (if (> line (document:line doc (- end 1)))
          (reverse acc)
          (loop (+ line 1) (cons (list (document:line-start doc line) (number->string line)) acc))))))

(define (cell-box line)
  (vector->list
    (view-js (format (string-append "(() => { const c = [...view.querySelectorAll('.view-gutter-cell')].find((c) => c.textContent === '~a');"
                                    " const r = c.getBoundingClientRect(); return [r.left, r.right, r.top, r.bottom, getComputedStyle(c).color]; })()")
               line))))

(test "beside a centred text the gutter stays at the view's edge, a press on its cell goes to the line's start, and a line's face does not colour its cells"
  (tables:set! views:gutter-sources numbers (views:gutter-column 20 "numbers" 3))
  (go! (line-start 1))
  (let* ([line (line-number "(define")] [plain (cell-box 1)] [code (cell-box line)])
    (check (< (car code) (- (car (text-box)) 100)))
    (check (near? (car code) (car plain)))
    (check (near? (caddr code) (caddr (rect (- line 1)))))
    (check-equal? (list-ref plain 4) (list-ref code 4))
    (click-at! (+ (car code) 2) (+ (caddr code) 5))
    (check-equal? (line-start line) (views:point v))
    (check-equal? '() (untrue)))
  (tables:remove! views:gutter-sources numbers))

(test "where lines do not wrap, a line's face reaches as far as the longest line does, and the text has no width of its own"
  (views:set-option! v views:wrap-lines #f)
  (go! (line-start 1))
  (let ([box (text-box)] [code (rect (- (line-number "(define") 1))]
        [scrolled (view-js "view.shadowRoot.getElementById('scroller').scrollWidth")])
    (check (near? (car box) (caddr box)))
    (check (> (- (cadr code) (car code)) (view-js "view.getBoundingClientRect().width")))
    (check (<= (- scrolled (- (cadr code) (car code))) 40)))
  (views:set-option! v views:wrap-lines #t)
  (settle!))
