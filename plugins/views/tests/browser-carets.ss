(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (haml) (tables) (views) (layout) (layout-split) (buffers) (document)
        (editing) (options) (views-test settled) (views-test box) (views-test reader) (views-test carets) (views-test prose)
        (views-test one-line))

(define page (test-browser:open (page-options [width 1000] [height 700]) views-test/reader:script))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define (settle! v) (views-test/settled:settle! page (views:id v)))

(define (painted v)
  (let ([id (views:id v)])
    (length (test-browser:call (lambda () (views-test/box:carets page id))))))

(define (named v)
  (evaluate (format "JSON.parse(document.getElementById('view-~a').getAttribute('carets') ?? '[]').map((c) => c[0])" (views:id v))))

(define (untrue v) (views-test/carets:untrue page v (views-test/reader:plain (views:buffer v))))

(define (show! b)
  (layout:switch-to-buffer b)
  (let ([v (layout:selected-view)])
    (test-browser:wait-for-applied page)
    (settle! v)
    v))

(define (wheel! v dx dy)
  (let* ([selector (format "#view-~a" (views:id v))]
         [box (test-browser:call (lambda () (element-box (car (page-query page selector)))))])
    (test-browser:call
      (lambda () (page-wheel! page (make-point (+ (rectangle-x box) 200) (+ (rectangle-y box) 100)) dx dy)))
    (settle! v)))

;; The position that stands at the left edge of the view's first row, as
;; the reader finds it.
(define (rows v)
  (evaluate (views-test/reader:call "rows" (views:id v) (views-test/reader:plain (views:buffer v)))))

(options:set! views:hand-scroll-moves-point #f)

(test "where lines do not wrap, a cursor in a part of a long line the page does not hold is named to the page by no caret and the page paints none; a key that moves it brings the view to it, and its caret is painted where it stands"
  (let ([b (buffers:make (buffers:free-name "one line") (string-append (views-test/one-line:text 750000) "\n"))])
    (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
    (let ([v (show! b)])
      (views:set-point! v 40001)
      (test-browser:wait-for-applied page)
      (settle! v)
      (check-equal? '(#(40001) 1 ()) (list (named v) (painted v) (untrue v)))
      (wheel! v -400000 0)
      (check-equal? 0 (evaluate (format "scrollBox(document.getElementById('view-~a')).scrollLeft" (views:id v))))
      (check-equal? '(#() 0 ()) (list (named v) (painted v) (untrue v)))
      (test-browser:press! page "C-f")
      (settle! v)
      (check-equal? '(#(40002) 1 ()) (list (named v) (painted v) (untrue v))))
    (buffers:kill! b)))

(define prose (buffers:make (buffers:free-name "prose") (views-test/prose:text 400)))

(define (line-start n) (document:line-start (buffers:document prose) n))

(test "cursors in rows the page holds only a stand-in for, above and below what it shows, have no caret, and the cursor in its rows has its own"
  (let ([v (show! prose)])
    (views:set-point! v (+ (line-start 200) 7))
    (test-browser:wait-for-applied page)
    (settle! v)
    (let ([above (views:add-cursor! v (+ (line-start 2) 3))] [below (views:add-cursor! v (+ (line-start 398) 3))])
      (test-browser:wait-for-applied page)
      (settle! v)
      (check-equal? (list (vector (+ (line-start 200) 7)) 1 '()) (list (named v) (painted v) (untrue v)))
      (views:remove-cursor! v above)
      (views:remove-cursor! v below))))

(test "a fold made over the cursor opens, and the caret stands at the cursor; a cursor at either edge of a fold has its caret at that edge of the fold's mark"
  (let ([v (show! prose)] [p (+ (line-start 12) 4)])
    (views:set-point! v p)
    (views:fold! v (line-start 11) (line-start 14))
    (test-browser:wait-for-applied page)
    (settle! v)
    (check-equal? (list '() 1 '()) (list (views:folds-at v p) (painted v) (untrue v)))
    (let ([start (+ (line-start 20) 6)] [end (+ (line-start 22) 9)])
      (views:fold! v start end)
      (let ([edges (lambda ()
                     (let ([c (let ([id (views:id v)]) (test-browser:call (lambda () (views-test/box:caret page id))))]
                           [f (evaluate (format "(() => { const r = document.querySelector('#view-~a .fold').getBoundingClientRect(); return [r.left, r.right, r.top, r.bottom]; })()"
                                                (views:id v)))])
                       (and c
                            (< (vector-ref f 2) (+ (rectangle-y c) (/ (rectangle-height c) 2)) (vector-ref f 3))
                            (list (< (abs (- (rectangle-x c) (vector-ref f 0))) 2.5) (< (abs (- (rectangle-x c) (vector-ref f 1))) 2.5)))))])
        (views:set-point! v start)
        (test-browser:wait-for-applied page)
        (settle! v)
        (check-equal? '(1 (#t #f)) (list (painted v) (edges)))
        (views:set-point! v end)
        (test-browser:wait-for-applied page)
        (settle! v)
        (check-equal? '(1 (#f #t)) (list (painted v) (edges))))
      (views:unfold! v start))))

(tables:define-table run-keys)

(buffers:define-layer rows-above)

(buffers:define-kind run-row (content atom)
  (draw (lambda (node view)
          (haml (:div.run-row (:button ([type "button"] [tabindex "-1"] [data-tuna-at (views:keymap-mark run-keys)]) "Run"))))))

(test "a cursor on a line under a row of buttons drawn before the line's start, empty or holding text, has its caret on the line's own row below the buttons, and C-n and C-p stop on the empty line"
  (let* ([b (buffers:make (buffers:free-name "rows above") "(a)\n\n(b)\n")]
         [start (lambda (n) (document:line-start (buffers:document b) n))])
    (for-each (lambda (n) (buffers:add-span! (buffers:layer b rows-above) (start n) (start n) (list (cons 'before (run-row '())))))
              '(2 3))
    (let* ([v (show! b)]
           [below-row? (lambda (n)
                         (let ([c (let ([id (views:id v)]) (test-browser:call (lambda () (views-test/box:caret page id))))]
                               [r (evaluate (format "(() => { const r = document.querySelector('#view-~a .line[data-tuna-at=\"t~a\"] .run-row').getBoundingClientRect(); return r.bottom; })()"
                                                    (views:id v) (start n)))])
                           (and c (> (rectangle-height c) 0) (>= (rectangle-y c) (- r 0.5)))))])
      (views:set-point! v (start 1))
      (test-browser:wait-for-applied page)
      (settle! v)
      (test-browser:press! page "C-n")
      (settle! v)
      (check-equal? (list (start 2) 1 #t) (list (views:point v) (painted v) (below-row? 2)))
      (test-browser:press! page "C-n")
      (settle! v)
      (check-equal? (list (start 3) 1 #t) (list (views:point v) (painted v) (below-row? 3)))
      (test-browser:press! page "C-p")
      (settle! v)
      (check-equal? (start 2) (views:point v)))
    (buffers:kill! b)))

(test "a cursor at the buffer's very end, on its empty last line, has its caret at that line's start"
  (let ([v (show! prose)])
    (test-browser:press! page "M->")
    (settle! v)
    (check-equal? (- (document:length (buffers:document prose)) 1) (views:point v))
    (check-equal? '(1 ()) (list (painted v) (untrue v)))
    (let ([last (vector-ref (rows v) (- (vector-length (rows v)) 1))])
      (check-equal? (vector (views:point v) (views:point v)) last))))

(test "two views of one buffer, one that wraps its lines and one that does not, each paint the caret of their own cursor where their own layout puts it"
  (let ([wrapping (show! prose)])
    (test-browser:press! page "C-x 3")
    (let ([plain (car (remq wrapping (layout:views)))])
      (views:set-option! plain views:wrap-lines #f)
      (views:set-point! wrapping (+ (line-start 9) 130))
      (views:set-point! plain (+ (line-start 16) 11))
      (test-browser:wait-for-applied page)
      (settle! wrapping)
      (settle! plain)
      (check-equal? '(1 () 1 ()) (list (painted wrapping) (untrue wrapping) (painted plain) (untrue plain)))
      (check (evaluate (format "document.getElementById('view-~a').classList.contains('nowrap') && !document.getElementById('view-~a').classList.contains('nowrap')"
                               (views:id plain) (views:id wrapping))))
      (layout:select! wrapping)
      (test-browser:press! page "C-x 1"))))

(buffers:define-kind carets-page (content nodes))
(buffers:define-kind carets-para)
(buffers:define-kind carets-word (inline))

;; Where each "three" starts in B.
(define (threes b)
  (let ([doc (buffers:document b)])
    (filter (lambda (p) (equal? "three" (buffers:text-between doc p (+ p 5))))
            (iota (- (document:length doc) 5)))))

(test "where two nodes in a line meet, with or without a node of no text between them, the caret stands at the one point all their edges share, and Down lands on the stop there, which only the server can tell from the other positions at that point"
  (let* ([b (buffers:make (buffers:free-name "nodes")
              (carets-page '()
                (carets-para '() "one " (carets-word '() "two") (carets-word '() "three") " four\n")
                (carets-para '() "one " (carets-word '() "two") (carets-word '() "three") " four\n")
                (carets-para '() "one " (carets-word '() "two") (carets-word '() "") (carets-word '() "three") " four\n")))]
         [v (show! b)] [met (threes b)]
         [true? (lambda () (list (painted v) (views-test/carets:untrue page v (views-test/reader:runs b))))]
         [down (lambda ()
                 (let ([reports (test-runner:reports-during (lambda () (test-browser:press! page "<down>") (settle! v)))])
                   (list (map condition-message reports) (views:point v))))])
    (check-equal? met (map (lambda (p) (buffers:stop b (- p 2))) met))
    (views:set-point! v (car met))
    (test-browser:wait-for-applied page)
    (settle! v)
    (check-equal? '(1 ()) (true?))
    (check-equal? (list '() (cadr met)) (down))
    (check-equal? '(1 ()) (true?))
    (check-equal? (list '() (caddr met)) (down))
    (check-equal? '(1 ()) (true?))
    (buffers:kill! b)))

;; The reader of rows, given markup of the test's own making, marked as
;; a view's rows are, in a box that STYLE lays out in a font whose
;; characters are all as wide: the value of the script BODY, which has
;; the reader as reader. A place is told as where it lies across and
;; down in whole pixels.
(define (reading style html body)
  (evaluate
    (format (string-append
              "(async () => { const { read } = await import('views-rows');"
              " const box = document.createElement('div');"
              " box.style.cssText = 'position: fixed; left: 0; top: 0; font: 16px monospace; white-space: pre-wrap; ' + ~s;"
              " box.innerHTML = ~s; document.body.append(box);"
              " const reader = read([...box.children], box.getBoundingClientRect().left, () => false);"
              " const place = (pos, side) => { const c = reader.caret(pos, side); return c === null ? null : [Math.round(c.x), Math.round(c.top)]; };"
              " const value = ~a; box.remove(); return value; })()")
            style html body)))

(test "the reader of rows lays a position that no text starts or ends at where the text after it starts, but not where a stand-in for text the page does not hold lies between what is laid before the position and after it"
  (let* ([row (lambda (between)
                (string-append "<div data-tuna-at=\"t1\"><span data-tuna-at=\"t1\">abcd</span>" between
                               "<span data-tuna-at=\"t9\">ijkl</span></div>"))]
         [places "[1, 5, 7, 9, 13].map((p) => place(p, 1))"]
         [whole (reading "" (row "<span data-tuna-count=\"0\"></span>") places)]
         [cut (reading "" (row "<span data-tuna-count=\"2\"></span>") places)])
    (check-equal? (vector-ref whole 3) (vector-ref whole 2))
    (check (vector? (vector-ref whole 2)))
    (check-equal? (list (vector-ref whole 0) (vector-ref whole 1) 'null (vector-ref whole 3) (vector-ref whole 4))
                  (vector->list cut))))

(test "where a row breaks between a text and a text that draws nothing, standing where the next text starts, the reader lays the upstream side of their position at the end of the upper row and the downstream side at the start of the lower, whichever row the empty text is laid on"
  (for-each
    (lambda (break)
      (let* ([sides (reading "width: 6ch"
                      (string-append "<div data-tuna-at=\"t1\"><span data-tuna-at=\"t1\">aaaa </span>" break
                                     "<span id=\"nothing\" data-tuna-at=\"t6\"></span><span data-tuna-at=\"t6\">bbbb</span></div>")
                      (string-append "[place(6, -1), place(6, 1), place(5, 1), place(7, 1),"
                                     " Math.round(document.getElementById('nothing').getClientRects()[0].top)]"))]
             [up (vector-ref sides 0)] [down (vector-ref sides 1)] [before (vector-ref sides 2)] [after (vector-ref sides 3)])
        (check-equal? (vector-ref (if (string=? break "") up down) 1) (vector-ref sides 4))
        (check-equal? (vector-ref before 1) (vector-ref up 1))
        (check (> (vector-ref up 0) (vector-ref before 0)))
        (check-equal? (vector-ref after 1) (vector-ref down 1))
        (check-equal? 0 (vector-ref down 0))
        (check (< (vector-ref up 1) (vector-ref down 1)))))
    ;; The browser lays the empty text on the upper row where the row
    ;; breaks by itself, and on the lower where a break before it is
    ;; forced.
    '("" "<br>")))

(test "the reader of rows names as laid at a landing's point only positions on the landing's row: the end of a node that runs on to the row below, though it lies as far across, is not among them"
  (let ([landing (reading "width: 10ch"
                   (string-append "<div data-tuna-at=\"t1\"><span data-tuna-at=\"t1\">abcd</span>"
                                  "<span data-tuna-at=\"n5\" data-to=\"9\">xxxxxx xx</span></div>"
                                  "<div data-tuna-at=\"t10\"><span data-tuna-at=\"t10\">efgh</span></div>")
                   "(() => { const m = reader.move(12, 1, null, -1); return [m.pos, m.found, m.span, place(3, 1), place(9, -1)]; })()")])
    (check-equal? '(3 1 null) (list (vector-ref landing 0) (vector-ref landing 1) (vector-ref landing 2)))
    (check-equal? (vector-ref (vector-ref landing 3) 0) (vector-ref (vector-ref landing 4) 0))
    (check (< (vector-ref (vector-ref landing 3) 1) (vector-ref (vector-ref landing 4) 1)))))

;; A move the reader of rows makes over markup of the test's making: the
;; position it names, its side, the rows it went, the positions it
;; names beside it and the side they lie on.
(define (moving style html pos side goal rows)
  (vector->list
    (reading style html
      (format "(() => { const m = reader.move(~a, ~a, ~a, ~a); return m === null ? [null] : [m.pos, m.side, m.found, m.span, m.others]; })()"
              pos side (or goal "null") rows))))

(test "the reader of rows names the end of a line, and of a block whose text no line break ends, alone: the line or block below starts at another place, whatever lies between the two positions"
  (let ([lines (string-append "<div class=\"line\" data-tuna-at=\"t1\">abcdef</div>"
                              "<div class=\"line\" data-tuna-at=\"t8\">gh</div>")]
        [blocks (string-append "<div data-tuna-at=\"n1\" data-to=\"9\"><div data-tuna-at=\"t2\">abcdef</div></div>"
                               "<div data-tuna-at=\"n9\" data-to=\"13\"><div data-tuna-at=\"t10\">gh</div></div>")])
    (check-equal? '(7 1 1 null 1) (moving "" lines 10 1 500 -1))
    (check-equal? '(8 1 1 null 1) (moving "" lines 4 1 0 1))
    (check-equal? '(8 1 1 null 1) (moving "" blocks 12 1 500 -1))
    (check-equal? '(10 1 1 null 1) (moving "" blocks 4 1 0 1))
    (let ([places (reading "" lines "[place(7, 1), place(7, -1), place(8, 1), place(8, -1)]")])
      (check-equal? (vector-ref places 0) (vector-ref places 1))
      (check-equal? (vector-ref places 2) (vector-ref places 3))
      (check (< (vector-ref (vector-ref places 0) 1) (vector-ref (vector-ref places 2) 1))))))

(test "where a row breaks between two nodes of a line, the reader of rows names every position from the end of the upper node's text to the start of the lower's at the upper row's end, as their upstream side, and at the lower row's start; either position is laid upstream at the first and downstream at the second; on one row each is laid at its own edge"
  (let* ([html (string-append "<div class=\"line\" data-tuna-at=\"t1\">"
                              "<span data-tuna-at=\"n1\" data-to=\"8\"><span data-tuna-at=\"t2\">aaaa-</span></span>"
                              "<span data-tuna-at=\"n8\" data-to=\"14\"><span style=\"padding-left: 2ch\" data-tuna-at=\"t9\">bbbb</span></span></div>"
                              "<div class=\"line\" data-tuna-at=\"t15\">cc</div>")]
         [places "[place(7, -1), place(7, 1), place(9, -1), place(9, 1), place(8, -1), place(8, 1)]"]
         [broken (reading "width: 8ch" html places)] [whole (reading "width: 20ch" html places)])
    (check-equal? '(7 -1 2 #(7 9) -1) (moving "width: 8ch" html 16 1 500 -2))
    (check-equal? '(9 1 1 #(7 9) 1) (moving "width: 8ch" html 16 1 0 -1))
    (check-equal? '(9 1 1 #(7 9) 1) (moving "width: 8ch" html 3 1 0 1))
    (check-equal? (vector-ref broken 0) (vector-ref broken 2))
    (check-equal? (vector-ref broken 1) (vector-ref broken 3))
    (check-equal? (list (vector-ref broken 0) (vector-ref broken 1)) (list (vector-ref broken 4) (vector-ref broken 5)))
    (check (< (vector-ref (vector-ref broken 0) 1) (vector-ref (vector-ref broken 1) 1)))
    (check-equal? (vector-ref whole 0) (vector-ref whole 1))
    (check-equal? (vector-ref whole 2) (vector-ref whole 3))
    (check (< (vector-ref (vector-ref whole 0) 0) (vector-ref (vector-ref whole 2) 0)))
    (check-equal? '((7 1 1 #(7 9) 1) (9 1 1 #(7 9) 1)) (map (lambda (x) (moving "width: 20ch" html 16 1 x -1)) '(50 65)))))

(test "a place the reader of rows cannot lay out on one of its sides, as where the text after it starts with a character that has no box, is laid on the other for either side, and a move that names it says nothing of a side"
  (let ([html (string-append "<div class=\"line\" data-tuna-at=\"t1\">"
                             "<span data-tuna-at=\"n1\" data-to=\"8\"><span data-tuna-at=\"t2\">aaaa-</span></span>"
                             "<span data-tuna-at=\"n8\" data-to=\"14\"><span data-tuna-at=\"t9\"><span style=\"display: none\">x</span>bbb</span></span></div>"
                             "<div class=\"line\" data-tuna-at=\"t15\">cc</div>")])
    (check-equal? '(7 1 2 #(7 9) 1) (moving "width: 7ch" html 16 1 500 -2))
    (let ([places (reading "width: 7ch" html "[place(7, 1), place(9, 1), place(9, -1)]")])
      (check-equal? (vector-ref places 0) (vector-ref places 1))
      (check-equal? (vector-ref places 0) (vector-ref places 2)))))

(test "the reader of rows offers no place in what a node marked as holding no stop holds, and the node's own two edges only where the text around it is not so marked itself; in a node whose own text holds none it offers the places of the nodes inside; beside a position at a node's opening or closing it names the positions on the other side of it"
  (let ([amid (string-append "<div class=\"line\" data-tuna-at=\"t1\"><span data-tuna-at=\"t1\">ab</span>"
                             "<span data-tuna-at=\"n3 stops-none\" data-to=\"9\"><span data-tuna-at=\"t4\">cdef</span></span>"
                             "<span data-tuna-at=\"t9\">gh</span></div>"
                             "<div class=\"line\" data-tuna-at=\"t12\">ijklmnopqr</div>")]
        [alone (string-append "<div class=\"line\" data-tuna-at=\"t1\"><span data-tuna-at=\"n1 stops-none\" data-to=\"7\">"
                              "<span data-tuna-at=\"t2\">cdef</span></span></div>"
                              "<div class=\"line\" data-tuna-at=\"t8\">ijklmnopqr</div>")]
        [prompt (string-append "<div><div data-tuna-at=\"n0 stops-children\" data-to=\"22\"><div class=\"line\" data-tuna-at=\"t1\">"
                               "<span data-tuna-at=\"n1 stops-none\" data-to=\"6\"><span data-tuna-at=\"t2\">Q: </span></span>"
                               "<span data-tuna-at=\"n6\" data-to=\"20\"><span data-tuna-at=\"t7\">inputinputxy</span></span></div></div></div>")]
        [ch (lambda (n) (format "~a * parseFloat(getComputedStyle(box).fontSize) * 0.6" n))])
    (check-equal? '((2 1 1 null 1) (3 1 1 #(3 4) 1) (3 1 1 #(3 4) 1) (9 1 1 #(8 9) 1) (9 1 1 #(8 9) 1) (10 1 1 null 1))
      (map (lambda (x) (moving "" amid 13 1 (ch x) -1)) '(1.2 2.2 3.4 4.6 5.8 6.8)))
    (check-equal? '((1 1 1 #(1 2) 1) (1 1 1 #(1 2) 1) (7 1 1 #(6 7) 1) (7 1 1 #(6 7) 1))
      (map (lambda (x) (moving "" alone 9 1 (ch x) -1)) '(0 1.4 2.8 9)))
    (check-equal? '((7 1 1 #(5 7) 1) (7 1 1 #(5 7) 1) (9 1 1 null 1))
      (map (lambda (x) (moving "width: 8ch; word-break: break-all" prompt 16 1 (ch x) -1)) '(0 2.2 5.2)))
    (let ([places (reading "" alone "[place(1, 1), place(7, 1), place(2, 1), place(6, 1)]")])
      (check-equal? (vector-ref places 0) (vector-ref places 2))
      (check-equal? (vector-ref places 1) (vector-ref places 3))
      (check (< (vector-ref (vector-ref places 0) 0) (vector-ref (vector-ref places 1) 0))))))

(define (barred-rows n)
  (apply string-append
    (map (lambda (i)
           (let ([at (+ 10 (* i 4))])
             (format "<div data-tuna-at=\"n~a stops-none\" data-to=\"~a\"><div class=\"line\" data-tuna-at=\"t~a\">x</div></div>" at (+ at 4) (+ at 1))))
         (iota n))))

(test "a walk of the reader of rows passes a thousand rows that offer no place and lands on the row after them; past 1,024 such rows it gives the walk up, as a layout it cannot read; and where the rows it holds end among them it lands on the cursor's own row, having gone none"
  (let ([first "<div class=\"line\" data-tuna-at=\"t1\">abcd</div>"]
        [last (lambda (n) (format "<div class=\"line\" data-tuna-at=\"t~a\">wxyz</div>" (+ 10 (* n 4))))])
    (check-equal? (list (+ 10 4000 2) 1 1 'null 1)
      (moving "" (string-append "<div>" first (barred-rows 1000) (last 1000) "</div>") 3 1 "null" 1))
    (check-equal? "Unreadable"
      (reading "" (string-append "<div>" first (barred-rows 1030) (last 1030) "</div>")
        "(() => { try { reader.move(3, 1, null, 1); return 'landed' } catch (e) { return e.constructor.name } })()"))
    (check-equal? '(3 1 0 null 1) (moving "" (string-append "<div>" first (barred-rows 20) "</div>") 3 1 "null" 1))))

(define (around-atom atom)
  (string-append "<div><div class=\"line\" data-tuna-at=\"t1\">abcdefgh</div>"
                 "<div data-tuna-at=\"n10\" data-to=\"11\" style=\"display: contents\">" atom "</div>"
                 "<div class=\"line\" data-tuna-at=\"t11\">ijklmnop</div></div>"))

(test "the reader of rows takes a token that stands in no text for a row of its own, whose only place is its start: a walk lands there from either side, whatever the goal, and goes on past it; a token that shows no box is no row, and a walk passes it"
  (let ([boxed (around-atom "<div>-------</div>")]
        [boxless (around-atom "<hr style=\"border: 0; height: 0; margin: 4px 0\">")])
    (check-equal? '((10 1 1 null 1) (10 1 1 null 1) (10 1 1 null 1) (10 1 1 null 1))
      (list (moving "" boxed 3 1 "null" 1) (moving "" boxed 3 1 500 1) (moving "" boxed 13 1 "null" -1) (moving "" boxed 13 1 500 -1)))
    (check-equal? '((11 1 1 null 1) (1 1 1 null 1) (13 1 2 null 1) (3 1 2 null 1))
      (list (moving "" boxed 10 1 "null" 1) (moving "" boxed 10 1 "null" -1) (moving "" boxed 3 1 "null" 2) (moving "" boxed 13 1 "null" -2)))
    (check-equal? '((13 1 1 null 1) (3 1 1 null 1) (13 1 1 null 1))
      (list (moving "" boxless 3 1 "null" 1) (moving "" boxless 13 1 "null" -1) (moving "" boxless 3 1 "null" 2)))))

(test "the reader of rows lays a line under a datum drawn before its start, as a row of buttons, on the line's own row below the datum: an empty line keeps its place, and a walk lands there from either side"
  (let ([html (string-append "<div><div class=\"line\" data-tuna-at=\"t1\">abcd</div>"
                             "<div class=\"line\" data-tuna-at=\"t6\"><span class=\"datum\" data-tuna-at=\"n6\" data-to=\"6\">"
                             "<div id=\"above-empty\"><button data-tuna-at=\"k1 clickable\">Run</button></div></span><br></div>"
                             "<div class=\"line\" data-tuna-at=\"t7\"><span class=\"datum\" data-tuna-at=\"n7\" data-to=\"7\">"
                             "<div id=\"above-text\"><button data-tuna-at=\"k1 clickable\">Run</button></div></span>"
                             "<span data-tuna-at=\"t7\">efgh</span></div></div>")])
    (let ([laid (reading "" html
                  (string-append "[place(6, 1), place(7, 1), Math.round(document.getElementById('above-empty').getBoundingClientRect().bottom),"
                                 " Math.round(document.getElementById('above-text').getBoundingClientRect().bottom)]"))])
      (check (vector? (vector-ref laid 0)))
      (check (>= (vector-ref (vector-ref laid 0) 1) (vector-ref laid 2)))
      (check (>= (vector-ref (vector-ref laid 1) 1) (vector-ref laid 3))))
    (check-equal? '((6 1 1 null 1) (6 1 1 null 1) (7 1 1 null 1) (1 1 1 null 1))
      (list (moving "" html 1 1 "null" 1) (moving "" html 7 1 "null" -1) (moving "" html 6 1 "null" 1) (moving "" html 6 1 "null" -1)))
    (let ([tall (string-append "<div><div class=\"line\" data-tuna-at=\"t1\">abcd</div>"
                               "<div class=\"line\" data-tuna-at=\"t6\"><span class=\"datum\" data-tuna-at=\"n6\" data-to=\"6\">"
                               "<div id=\"above-empty\" style=\"height: 60px\"><button data-tuna-at=\"k1 clickable\">Run</button></div></span><br></div>"
                               "<div class=\"line\" data-tuna-at=\"t7\">efgh</div></div>")])
      (let ([laid (reading "" tall "[place(6, 1), Math.round(document.getElementById('above-empty').getBoundingClientRect().bottom)]")])
        (check (>= (vector-ref (vector-ref laid 0) 1) (vector-ref laid 1))))
      (check-equal? '((1 1 1 null 1) (7 1 1 null 1))
        (list (moving "" tall 6 1 "null" -1) (moving "" tall 6 1 "null" 1))))))

(test "a node drawn without its text, whose mark says that no cursor stands in it, is a place for the reader of rows only at its two edges in text that offers places: standing in no text it is a row the walk passes, and in text that holds no stop of its own it offers nothing"
  (let ([block (string-append "<div><div class=\"line\" data-tuna-at=\"t1\">abcd</div>"
                              "<div data-tuna-at=\"n6 stops-none\" data-to=\"14\" style=\"display: contents\"><div>hidden</div></div>"
                              "<div class=\"line\" data-tuna-at=\"t15\">wxyz</div></div>")]
        [held (string-append "<div><div data-tuna-at=\"n0 stops-children\" data-to=\"30\"><div class=\"line\" data-tuna-at=\"t1\">"
                             "<span data-tuna-at=\"t1\">own </span><span data-tuna-at=\"n5 stops-none\" data-to=\"12\">hidden</span>"
                             "<span data-tuna-at=\"t12\"> own </span><span data-tuna-at=\"n17\" data-to=\"24\"><span data-tuna-at=\"t18\">child</span></span>"
                             "</div></div><div class=\"line\" data-tuna-at=\"t31\">abcdefghijklmnopqrstuvwxyz</div></div>")]
        [amid (string-append "<div class=\"line\" data-tuna-at=\"t1\"><span data-tuna-at=\"t1\">ab</span>"
                             "<span data-tuna-at=\"n3 stops-none\" data-to=\"9\">hidden</span><span data-tuna-at=\"t9\">gh</span></div>"
                             "<div class=\"line\" data-tuna-at=\"t12\">ijklmnopqr</div>")]
        [ch (lambda (n) (format "~a * parseFloat(getComputedStyle(box).fontSize) * 0.6" n))])
    (check-equal? '((17 1 1 null 1) (3 1 1 null 1)) (list (moving "" block 3 1 "null" 1) (moving "" block 17 1 "null" -1)))
    (check-equal? '((18 1 1 #(17 18) 1) (18 1 1 #(17 18) 1) (18 1 1 #(17 18) 1) (18 1 1 #(17 18) 1))
      (map (lambda (x) (moving "" held 33 1 (ch x) -1)) '(0 3 6 9)))
    (check-equal? '(2 3 3 3 9 10) (map (lambda (x) (car (moving "" amid 13 1 (ch x) -1))) '(1.2 2.2 3.4 4.6 5.8 8.8)))))

(test "the reader of rows takes for the row past a row the nearest block past it down the page, and of the blocks side by side there the nearest across: a wide block further on does not draw a walk whose goal lies beside a narrow one, and a taller block beside the row is no row past it"
  (let ([narrow (string-append "<div><div class=\"line\" data-tuna-at=\"t1\">a wide first line of text</div>"
                               "<div style=\"margin-left: 30ch; width: 6ch\"><div class=\"line\" data-tuna-at=\"t30\">name1</div></div>"
                               "<div style=\"margin-left: 30ch; width: 6ch\"><div class=\"line\" data-tuna-at=\"t40\">name2</div></div></div>")]
        [beside (string-append "<div style=\"display: flex; align-items: flex-start\">"
                               "<div style=\"width: 10ch\"><div class=\"line\" data-tuna-at=\"t1\">aa</div><div class=\"line\" data-tuna-at=\"t10\">bb</div></div>"
                               "<div style=\"width: 10ch\"><div class=\"line\" style=\"line-height: 3\" data-tuna-at=\"t20\">cc</div>"
                               "<div class=\"line\" data-tuna-at=\"t30\">dd</div></div></div>")]
        [ch (lambda (n) (format "~a * parseFloat(getComputedStyle(box).fontSize) * 0.6" n))])
    (check-equal? '(30 30 35 35) (map (lambda (x) (car (moving "width: 60ch" narrow 42 1 (ch x) -1))) '(2 20 40 58)))
    (check-equal? '(3 21 26) (map (lambda (x) (car (moving "width: 60ch" narrow 32 1 (ch x) -1))) '(2 20 58)))
    (check-equal? '((30 1 1 null 1) (11 1 1 null 1) (20 1 1 null 1))
      (list (moving "" beside 10 1 "null" 1) (moving "" beside 2 1 "null" 1) (moving "" beside 30 1 "null" -1)))))

(test "a walk of the reader of rows up from below two thousand tokens that show nothing lands on the row above them, and asks the browser for the boxes of no token twice"
  (let* ([run (apply string-append
                (map (lambda (i) (format "<div data-tuna-at=\"n~a\" data-to=\"~a\" style=\"display: contents\"><hr style=\"display: none\"></div>" (+ 10 i) (+ 11 i)))
                     (iota 2000)))]
         [walk (reading ""
                 (string-append "<div><div class=\"line\" data-tuna-at=\"t1\">abcd</div>" run "<div class=\"line\" data-tuna-at=\"t3010\">wxyz</div></div>")
                 (string-append
                   "(() => { const asked = new Map(); const boxes = Element.prototype.getClientRects;"
                   " Element.prototype.getClientRects = function () { asked.set(this, (asked.get(this) ?? 0) + 1); return boxes.call(this) };"
                   " try { const m = reader.move(3013, 1, null, -1); return [m.pos, m.found, asked.size, Math.max(...asked.values())] }"
                   " finally { Element.prototype.getClientRects = boxes } })()"))])
    (check-equal? '(4 1) (list (vector-ref walk 0) (vector-ref walk 1)))
    (check (> (vector-ref walk 2) 500))
    (check-equal? 1 (vector-ref walk 3))))

(test "from inside a box of its own rows that a line holds, the reader of rows walks down to the line's text after the box and up to its text before it: the line's block holds the box's block and is no block beside it"
  (let ([boxed (string-append "<div><div class=\"line\" data-tuna-at=\"t1\">aaaa</div>"
                              "<div class=\"line\" data-tuna-at=\"t10\"><span data-tuna-at=\"t10\">before </span>"
                              "<span data-tuna-at=\"n17\" data-to=\"25\" style=\"display: contents\"><div style=\"padding: 3px\"><span data-tuna-at=\"t18\">boxed</span></div></span>"
                              "<span data-tuna-at=\"t25\"> after</span></div>"
                              "<div class=\"line\" data-tuna-at=\"t40\">zzzz</div></div>")])
    (check-equal? '((27 1) (12 1) (42 2) (3 2))
      (map (lambda (rows) (let ([m (moving "" boxed 20 1 "null" rows)]) (list (car m) (caddr m)))) '(1 -1 2 -2)))))

(test "a token that stands for several positions is named by the reader of rows with all of them: its start with every position before its end, and its end with every position after its start, so that the server can take a stop inside it"
  (let ([card (string-append "<div><div class=\"line\" data-tuna-at=\"t1\">abcd</div>"
                             "<div data-tuna-at=\"n6\" data-to=\"14\" style=\"display: contents\"><div>a card</div></div>"
                             "<div class=\"line\" data-tuna-at=\"t15\">wxyz</div></div>")]
        [inline (string-append "<div class=\"line\" data-tuna-at=\"t1\"><span data-tuna-at=\"t1\">ab</span>"
                               "<span data-tuna-at=\"n3\" data-to=\"9\">hidden</span><span data-tuna-at=\"t9\">gh</span></div>"
                               "<div class=\"line\" data-tuna-at=\"t12\">ijklmnopqr</div>")]
        [ch (lambda (n) (format "~a * parseFloat(getComputedStyle(box).fontSize) * 0.6" n))])
    (check-equal? '((6 1 1 #(6 13) 1) (6 1 1 #(6 13) 1) (17 1 2 null 1))
      (list (moving "" card 3 1 "null" 1) (moving "" card 17 1 500 -1) (moving "" card 3 1 "null" 2)))
    (check-equal? '((3 1 1 #(3 8) 1) (9 1 1 #(4 9) 1))
      (map (lambda (x) (moving "" inline 13 1 (ch x) -1)) '(3 6)))))
