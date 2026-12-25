#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (haml) (design-tokens) (views) (layout) (buffers) (document) (editing) (isearch)
        (flash) (flash-test) (line-picker) (views-test settled) (views-test box) (views-test own))

(define page (test-browser:open (page-options [width 900] [height 900])))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define v (layout:selected-view))

(define (settle!) (views-test/settled:settle! page (views:id v)))

(define (press! keys) (test-browser:press! page keys) (settle!))

(define (show! nodes)
  (layout:switch-to-buffer (buffers:make (buffers:free-name "elements") (apply views-test/own:page '() nodes)))
  (settle!))

(define (doc) (buffers:document (views:buffer v)))

(define at
  (case-lambda
    [(text) (at text 0)]
    [(text from)
     (let ([n (string-length text)] [d (doc)])
       (let loop ([p from])
         (cond
           [(> (+ p n) (document:length d)) (assertion-violation 'at "not in the buffer" text)]
           [(equal? text (buffers:text-between d p (+ p n))) p]
           [else (loop (+ p 1))])))]))

(define (go! p) (views:set-point! v p) (settle!))

(define (here)
  (let ([d (doc)])
    (let loop ([p (views:point v)] [chars '()])
      (let ([t (document:token d p)])
        (if (and (char? t) (not (char=? t #\newline)))
            (loop (+ p 1) (cons t chars))
            (list->string (reverse chars)))))))

(define (walked key steps)
  (let loop ([k 0] [passed '()])
    (if (= k steps)
        (reverse passed)
        (begin (press! key) (loop (+ k 1) (cons (here) passed))))))

(define (in-view js) (evaluate (format "((view) => ~a)(document.getElementById('view-~a'))" js (views:id v))))

(show! (views-test/own:sample))

(test "the page holds the elements the kinds draw, each a child of the one around it, so rules by neighbour and by child hold"
  (check-equal? '#("H2" "P" "P" "UL") (in-view "[...view.querySelector('.sample').children].map((e) => e.tagName)"))
  (check-equal? '#(1 2 10 2 2 2 3 2)
    (in-view (string-append "['h2 + p', 'li + li', 'table > tbody > tr > td', 'table table table td', 'td > table', 'tr + tr', 'p:has(+ p), p:last-of-type, h2:first-child', 'section > ul, p > .line > strong']"
                            ".map((s) => view.querySelectorAll(s).length)"))))

(test "a paragraph's margins, a list's marks and a table's cells are the browser's own"
  (check (in-view "[...view.querySelectorAll('.sample > p')].map((p) => p.getBoundingClientRect()).every((r, i, all) => i === 0 || r.top - all[i - 1].bottom > 8)"))
  (check-equal? "list-item" (in-view "getComputedStyle(view.querySelector('li')).display"))
  (check (in-view "(() => { const [a, b] = [...view.querySelectorAll('td')].map((e) => e.getBoundingClientRect()); return a.top === b.top && a.bottom === b.bottom && a.right <= b.left + 1; })()")))

(define left-edge
  '("before" "Heading here" "Paragraph one has " "Paragraph two follows it." "apple item" "banana item" "cherry item"
    "corner cell" "inner one" "deepest left"))

(test "moves by rows go down the page's rows and back up them, into the tables inside a table's cells"
  (go! (at "before"))
  (check-equal? (cdr left-edge) (walked "C-n" (- (length left-edge) 1)))
  (check-equal? "flex left has some words that wrap in it, as a column's words do when the column is narrow" (car (walked "C-n" 1)))
  (check-equal? (reverse left-edge) (walked "C-p" (length left-edge))))

(test "a move by rows from a cell on the right goes to the cell below it"
  (go! (+ 2 (at "inner two")))
  (check-equal? "inner four" (let ([p (begin (press! "C-n") (views:point v))]) (go! (- p 2)) (here))))

(test "moves by characters pass through every letter of the tables, cell by cell, and back"
  (let* ([first (at "corner cell")] [last (at "beside the inner table")] [d (doc)]
         [letters (filter (lambda (p) (let ([t (document:token d p)]) (and (char? t) (not (char=? t #\newline))))) (map (lambda (i) (+ first i)) (iota (- last first))))]
         [passed (lambda (key end) (let loop ([seen (list (views:point v))])
                                     (test-browser:press! page key)
                                     (let ([p (views:point v)]) (if (or (= p end) (= p (car seen))) (cons p seen) (loop (cons p seen))))))])
    (go! first)
    (let ([forward (reverse (passed "C-f" last))])
      (check-equal? '() (filter (lambda (p) (not (memv p forward))) letters))
      (check (apply < forward)))
    (let ([back (passed "C-b" first)])
      (check-equal? '() (filter (lambda (p) (not (memv p back))) letters)))))

(define (letter-box p)
  (in-view
    (format (string-append
              "(() => { const walk = document.createTreeWalker(view.children[1], NodeFilter.SHOW_TEXT); const range = document.createRange();"
              " for (let t = walk.nextNode(); t !== null; t = walk.nextNode()) {"
              "   const mark = t.parentElement.closest('[data-tuna-at]'); const m = /^t(\\d+)$/.exec(mark.getAttribute('data-tuna-at')); if (m === null) continue;"
              "   const k = ~a - Number(m[1]); if (k < 0 || k >= t.data.length) continue;"
              "   range.setStart(t, k); range.setEnd(t, k + 1); const r = range.getBoundingClientRect(); return [r.left, r.top, r.width, r.height]; }"
              " return null; })()")
      p)))

(define (click-letter! p)
  (let ([r (letter-box p)])
    (for-each
      (lambda (type)
        (test-browser:call
          (lambda ()
            (cdp-call (page-session page) "Input.dispatchMouseEvent"
              (list (cons "type" type) (cons "x" (+ (vector-ref r 0) (* 0.2 (vector-ref r 2)))) (cons "y" (+ (vector-ref r 1) (* 0.5 (vector-ref r 3))))
                    (cons "button" "left") (cons "clickCount" 1))))))
      '("mousePressed" "mouseReleased"))
    (settle!)))

(define words '("strong words" " and more" "banana" "corner" "second cell" "inner two" "deepest right" "beside the" "column is" "flex right"))

(test "a click on a letter puts point before it, in every element"
  (for-each
    (lambda (word)
      (let ([p (+ 2 (at word))])
        (click-letter! p)
        (check-equal? (list word p) (list word (views:point v)))))
    words))

(test "the cursor is painted at the letter point is before, in every element"
  (for-each
    (lambda (word)
      (let ([p (+ 2 (at word))])
        (go! p)
        (let ([caret (test-browser:call (lambda () (views-test/box:caret page (views:id v))))] [r (letter-box p)])
          (check (< (abs (- (rectangle-x caret) (vector-ref r 0))) 2.5))
          (check (< (vector-ref r 1) (+ (rectangle-y caret) (/ (rectangle-height caret) 2)) (+ (vector-ref r 1) (vector-ref r 3)))))))
    words))

(define (places)
  (in-view "[...view.querySelectorAll('.sample, .sample *, table, table *, div[style]')].filter((e) => !e.matches('span')).map((e) => { const r = e.getBoundingClientRect(); return [r.left, r.top, r.width, r.height].map(Math.round); })"))

(define (during keys ready? look)
  (test-browser:press! page keys)
  (test-runner:wait-until ready?)
  (settle!)
  (let ([seen (look)])
    (press! "C-g")
    seen))

(define (faced face) (in-view (format "[...view.querySelectorAll('[data-face=\"~a\"]')].map((e) => e.textContent)" face)))

(test "a search, M-s l and a jump mark their words in the elements and move none of them, and a jump labels what it matches"
  (go! (at "before"))
  (let ([rest (places)])
    (check (> (vector-length rest) 30))
    (check-equal? (list rest '#("inner") '#("inner" "inner" "inner"))
      (during "C-s i n n e r" (lambda () (equal? '#("inner") (faced "match"))) (lambda () (list (places) (faced "match") (faced "match.other")))))
    (check-equal? rest
      (during "M-s l d e e p e s t" (lambda () (> (vector-length (in-view "[...view.querySelectorAll('[data-face]')].map(() => 1)")) 1)) places))
    (go! (at "before"))
    (check-equal? (list rest 4)
      (during "C-c ; i n n e" (lambda () (equal? "Flash [inne] (4): " (or (flash-test:prompt (test-browser:client page)) "")))
        (lambda () (list (places) (in-view "view.querySelectorAll('[data-flash-label]').length")))))
    (check-equal? rest (places))))

(test "the region holds the text from cell to cell, and moves none of them"
  (go! (+ 7 (at "corner cell")))
  (let ([rest (places)])
    (press! "C-SPC")
    (go! (+ 5 (at "inner two")))
    (check-equal? "cell|second cell of the row|inner one|inner"
      (evaluate "[...CSS.highlights.get('views-region')].map(String).join('|')"))
    (check-equal? rest (places))
    (press! "C-g")))

(define (rows n)
  (apply views-test/own:of views-test/own:grid "table" '()
    (map (lambda (i) (views-test/own:of views-test/own:boxes "tr" '() (views-test/own:of views-test/own:text "td" '() (format "row ~a\n" i)))) (iota n))))

;; What a key costs in styles the page reads, as its reader asks one of
;; each element once.
(define (styles-read key)
  (evaluate "(() => { const own = window.getComputedStyle; window.__read = 0; window.getComputedStyle = (...a) => { window.__read++; return own(...a); }; window.__own = own; })()")
  (press! key)
  (let ([n (evaluate "(() => { window.getComputedStyle = window.__own; return window.__read; })()")]) n))

(test "a key with the region over a large table reads the table no more often than one with the region over a line of it"
  (show! (list (rows 60)))
  (go! (at "row 58"))
  (press! "C-SPC")
  (let ([few (styles-read "C-b")])
    (press! "C-g")
    (go! (at "row 58"))
    (press! "C-SPC")
    (go! (at "row 2"))
    (let ([many (styles-read "C-b")])
      (check (> few 60))
      (check (< many (* 2 few))))
    (press! "C-g"))
  (show! (views-test/own:sample)))

(define (node-around text kind-tag)
  (let ([d (doc)])
    (let loop ([n (document:enclosing d (at text))])
      (if (equal? kind-tag (document:node-attribute n 'tag #f)) n (loop (document:enclosing d (document:node-start n)))))))

(define (tables) (in-view "[...view.querySelectorAll('table')].map((t) => t.innerText.trim().replace(/\\s+/g, ' '))"))

(test "a fold over words, a cell or a row of a table shows its mark in the table, and its words come back"
  (let ([whole (tables)])
    (define (folded start end)
      (views:fold! v start end)
      (settle!)
      (let ([seen (tables)])
        (views:unfold! v start)
        (settle!)
        seen))
    (go! (at "before"))
    (check-equal? "deepest left d…t" (vector-ref (folded (+ 1 (at "deepest right")) (+ 12 (at "deepest right"))) 2))
    (let ([cell (node-around "inner two" "td")] [row (node-around "inner one" "tr")])
      (check-equal? "inner one … deepest left deepest right inner four" (vector-ref (folded (document:node-start cell) (document:node-end cell)) 1))
      (check-equal? "… deepest left deepest right inner four" (vector-ref (folded (document:node-start row) (document:node-end row)) 1)))
    (check-equal? whole (tables))))

(test "a view narrowed to a table's words draws them in its elements"
  (views:narrow! v (at "inner one") (+ (at "deepest right") 13))
  (settle!)
  (check-equal? '#("inner one inner two deepest left deepest right" "inner one inner two deepest left deepest right" "deepest left deepest right") (tables))
  (go! (at "inner one"))
  (check-equal? '("deepest left") (walked "C-n" 1))
  (views:widen! v)
  (settle!))

(test "letters typed in an element go where point is, and the elements around stand as they stood"
  (go! (+ 5 (at "inner two")))
  (press! "x y")
  (check-equal? "innerxy two" (buffers:text-between (doc) (at "innerxy") (+ 11 (at "innerxy"))))
  (check-equal? "inner one innerxy two deepest left deepest right inner four" (vector-ref (tables) 1))
  (press! "RET")
  (check-equal? 2 (in-view "[...view.querySelectorAll('td')].find((e) => e.textContent.startsWith('innerxy')).querySelectorAll('.line').length"))
  (press! "DEL DEL DEL"))

(define (img-style property) (in-view (format "getComputedStyle(view.querySelector('img')).~a" property)))

(define (forced-colors! value)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setEmulatedMedia"
        (list (cons "features" (vector (list (cons "name" "forced-colors") (cons "value" value)))))))))

(test "a picture that is an element of its own shows the cursor before it and the region over it"
  (show! (list (views-test/own:plain '() "a\n")
               (views-test/own:of views-test/own:atom "img" '(("alt" . "") ("style" . "inline-size: 20px; block-size: 20px")))
               (views-test/own:plain '() "b\n")))
  (go! 2)
  (check-equal? '("none" "rgba(0, 0, 0, 0)") (list (img-style "outlineStyle") (img-style "backgroundColor")))
  (views:add-cursor! v 5)
  (settle!)
  (check-equal? '("solid" "2px") (list (img-style "outlineStyle") (img-style "outlineWidth")))
  (let ([other (img-style "outlineColor")])
    (views:remove-cursor! v (cadr (views:cursors v)))
    (go! 5)
    (check-equal? "solid" (img-style "outlineStyle"))
    (check (not (equal? other (img-style "outlineColor")))))
  (go! 2)
  (views:set-mark! v 8)
  (settle!)
  (check (not (equal? "rgba(0, 0, 0, 0)" (img-style "backgroundColor"))))
  (forced-colors! "active")
  (check-equal? "none" (img-style "forcedColorAdjust"))
  (let ([held (img-style "backgroundColor")])
    (views:set-mark! v #f)
    (go! 5)
    (check-equal? '("auto" "solid" #t #t)
      (list (img-style "forcedColorAdjust") (img-style "outlineStyle")
            (not (equal? held (img-style "backgroundColor")))
            (in-view "getComputedStyle(view.querySelector('img')).outlineColor === getComputedStyle(document.body).color"))))
  (forced-colors! "none")
  (views:set-mark! v #f))

(define (draw-empty node view) (haml (:b)))
(define (draw-own-empty node view) (views:draw-element view node "b" '() (lambda () '())))
(buffers:define-kind empty (inline) (draw draw-empty))
(buffers:define-kind own-empty (inline) (draw draw-own-empty))
(buffers:define-kind picture (content atom) (draw (lambda (node view) (haml (:img ([alt ""]))))))

;; What the page shows of a key before Tuna answers it comes from the
;; page's own reading of the line.
(test "the page reads a line that holds an element of a kind's own as it reads one that holds an ordinary node"
  (define (reading node)
    (show! (list (views-test/own:plain '() "abc" node "def\n")))
    (evaluate
      (string-append
        "import('views-rows').then(({ read }) => { const r = read([document.querySelector('.line')], 0, () => false);"
        " return [r.line(3), ...[4, 5, 6, 7, 8].map((p) => r.stop(p)), ...[4, 5, 6, 7, 8].map((p) => r.adjacent(p, 1))]; })")))
  (let ([ordinary (reading (empty '()))])
    (check-equal? '#(2 10) (vector-ref ordinary 0))
    (check-equal? ordinary (reading (own-empty '()))))
  (let ([ordinary (reading (picture '()))])
    (check-equal? '#(2 9) (vector-ref ordinary 0))
    (check-equal? ordinary (reading (views-test/own:of views-test/own:atom "img" '(("alt" . "")))))))

(define (draw-field node view) (haml (:b (views:draw-children view node))))
(buffers:define-kind field (inline) (draw draw-field))

(test "the browser's caret goes in an empty element of a kind's own, and text typed there stays in it, as in an ordinary node"
  (define (typed node)
    (show! (list (views-test/own:plain '() "abc" node "def\n") (views-test/own:of views-test/own:text "p" '() "\n")))
    (go! 6)
    (let ([caret (evaluate "(() => { const s = document.getSelection(); return [s.anchorNode.closest?.('[data-tuna-at]').getAttribute('data-tuna-at') ?? null, s.anchorOffset, s.isCollapsed]; })()")])
      (test-browser:type! page "xy")
      (settle!)
      (list caret (in-view "view.querySelector('b').textContent") (buffers:text-between (doc) 0 (document:length (doc))) (views:point v))))
  (let ([ordinary (typed (field '()))])
    (check-equal? '(#("t6" 0 #t) "xy" 8) (list (car ordinary) (cadr ordinary) (cadddr ordinary)))
    (check-equal? ordinary (typed (views-test/own:of views-test/own:run "b" '()))))
  (go! (- (document:length (doc)) 3))
  (test-browser:type! page "z")
  (settle!)
  (check-equal? "z" (in-view "view.querySelector('p > .line').textContent")))

(show! (apply append (map (lambda (i) (views-test/own:sample)) (iota 12))))

(test "in a page longer than the view, a scroll and moves by rows go through every table to the end and back"
  (go! (at "before"))
  (press! "C-v")
  (press! "C-v")
  (check (in-view "scrollBox(view).scrollTop > 900"))
  (check (> (views:point v) (at "after")))
  (go! (at "before"))
  (let* ([seen (let loop ([k 0] [seen '()]) (if (= k 90) (reverse seen) (begin (test-browser:press! page "C-n") (loop (+ k 1) (cons (here) seen)))))])
    (check-equal? 90 (length seen))
    (check (>= (length (filter (lambda (s) (string=? s "deepest left")) seen)) 6))
    (settle!)
    (check (in-view "(() => { const a = view.getBoundingClientRect(); const c = caretOf(view)?.getBoundingClientRect(); return c !== undefined && c.top >= a.top && c.bottom <= a.bottom; })()"))
    (let ([p (views:point v)])
      (check-equal? (cdr (reverse (cons "before" seen)))
        (let loop ([k 0] [back '()]) (if (= k 90) (reverse back) (begin (test-browser:press! page "C-p") (loop (+ k 1) (cons (here) back)))))))))
