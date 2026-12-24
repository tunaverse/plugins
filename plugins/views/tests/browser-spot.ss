#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (haml) (tables) (keys) (commands) (views) (layout) (buffers) (document) (editing) (options)
        (views-test settled) (views-test text))

(define page (test-browser:open (page-options [width 1000] [height 700])))

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(evaluate views-test/settled:install-js)

(define (id) (views:id (layout:selected-view)))

(define (settle!)
  (test-browser:wait-for-applied page)
  (evaluate (format "window.__settled(~a)" (id))))

(define (show! text wrap?)
  (let ([b (buffers:make (buffers:free-name "spot") text)])
    (buffers:with-buffer b (options:set-local! views:wrap-lines wrap?))
    (layout:switch-to-buffer b)
    (settle!)
    b))

;; The page's own layout says which character lies under a point: the
;; caret the browser puts there, read as the code points before it in its
;; stretch of text. A point on the edge between two lines, where the
;; element under it is not the one the caret is in, or one off all text,
;; is not judged.
(define (caret-at x y)
  (evaluate
    (format (string-append
              "(() => { const c = document.caretPositionFromPoint(~a, ~a); const t = c.offsetNode; if (t.nodeType !== Node.TEXT_NODE) return false;"
              " const m = t.parentElement.closest('[data-tuna-at]'); if (!document.elementFromPoint(~a, ~a).closest('[data-tuna-at]').contains(m)) return false; const r = document.createRange(); r.selectNodeContents(m); r.setEnd(t, c.offset);"
              " return [m.getAttribute('data-tuna-at'), [...r.toString()].length]; })()")
            x y x y)))

(define (press-at! x y)
  (test-browser:call (lambda () (cdp-call (page-session page) "Input.dispatchMouseEvent"
                                  (list (cons "type" "mousePressed") (cons "x" x) (cons "y" y) (cons "button" "left") (cons "buttons" 1) (cons "clickCount" 1))))))

(define (release-at! x y)
  (test-browser:call (lambda () (cdp-call (page-session page) "Input.dispatchMouseEvent"
                                  (list (cons "type" "mouseReleased") (cons "x" x) (cons "y" y) (cons "button" "left") (cons "buttons" 0) (cons "clickCount" 1))))))

(define (click-at! x y)
  (press-at! x y)
  (release-at! x y)
  (settle!))

;; A point right of the last row of the view's Kth line, by its own boxes.
(define (past-end-of k)
  (evaluate
    (format (string-append
              "(() => { const l = document.querySelectorAll('#view-~a .line')[~a]; const r = document.createRange(); r.selectNodeContents(l);"
              " const bs = [...r.getClientRects()].filter((b) => b.width > 0); const b = bs[bs.length - 1];"
              " return [Math.round(b.right) + 40, Math.round((b.top + b.bottom) / 2)] })()")
            (id) k)))

;; The view shows its buffer from the top, so its Kth line is the
;; buffer's line K + 1.
(define (line-end b k)
  (- (document:line-start (buffers:document b) (+ k 2)) 1))

(define (click-past-end! k)
  (let ([at (past-end-of k)])
    (press-at! (vector-ref at 0) (vector-ref at 1))
    (settle!)
    (release-at! (vector-ref at 0) (vector-ref at 1))
    (settle!)
    (views:point (layout:selected-view))))

(define (mark-position mark count)
  (+ (string->number (substring mark 1 (string-length mark))) count))

(define (clicks-land text wrap? n)
  (let ([b (show! text wrap?)])
    (let ([box (evaluate (format "(() => { const r = document.getElementById('view-~a').getBoundingClientRect(); return [r.left, r.top, r.width, r.height] })()" (id)))])
      (let loop ([k 0] [seed 7] [ok 0] [bad '()])
        (if (= k n)
            (list ok (reverse bad))
            (let* ([x (+ (vector-ref box 0) 20 (mod (* seed 37) (exact (floor (- (vector-ref box 2) 60)))))]
                   [y (+ (vector-ref box 1) 10 (mod (* seed 53) (exact (floor (- (vector-ref box 3) 40)))))]
                   [caret (caret-at x y)])
              (if (not caret)
                  (loop k (mod (+ (* seed 31) 11) 9973) ok bad)
              (begin
              (click-at! x y)
              (let ([want (mark-position (vector-ref caret 0) (vector-ref caret 1))] [got (views:point (layout:selected-view))])
                (if (= want got)
                    (loop (+ k 1) (mod (+ (* seed 31) 11) 9973) (+ ok 1) bad)
                    (loop (+ k 1) (mod (+ (* seed 31) 11) 9973) ok (cons (list x y want got) bad))))))))))))

(define prose
  (apply string-append (map (lambda (i) (format "Paragraph ~a: the quick brown fox jumps over the lazy dog, again and again, until the line wraps more than once in this view.\n" i)) (iota 40))))

(test "fifty clicks in ordinary text land where the page's caret is"
  (check-equal? '(50 ()) (clicks-land (apply string-append (map (lambda (i) (format "line ~a of short text\n" i)) (iota 200))) #f 50)))

(test "fifty clicks in wrapped prose land where the page's caret is"
  (check-equal? '(50 ()) (clicks-land prose #t 50)))

(test "M-r moves point to the middle line, then the top and the bottom"
  (let ([b (show! (apply string-append (map (lambda (i) (format "line ~a\n" i)) (iota 300))) #f)])
    (test-browser:press! page "M-r")
    (settle!)
    (let ([middle (document:line (buffers:document b) (views:point (layout:selected-view)))])
      (test-browser:press! page "M-r")
      (settle!)
      (let ([top (document:line (buffers:document b) (views:point (layout:selected-view)))])
        (test-browser:press! page "M-r")
        (settle!)
        (let ([bottom (document:line (buffers:document b) (views:point (layout:selected-view)))])
          (check-equal? 1 top)
          (check (< top middle bottom)))))))

(define short-lines (apply string-append (map (lambda (i) (format "line ~a of short text\n" i)) (iota 40))))

(test "a click right of a line's end lands at its end"
  (let ([b (show! short-lines #f)])
    (check-equal? (line-end b 5) (click-past-end! 5))))

(test "a click right of a wrapped line's end lands at its end"
  (let ([b (show! prose #t)])
    (check-equal? (line-end b 3) (click-past-end! 3))))

(test "a click right of the buffer's last line lands at the buffer's end"
  (let ([b (show! "one\ntwo\nthe last line" #f)])
    (check-equal? (+ (document:line-start (buffers:document b) 3) (string-length "the last line")) (click-past-end! 2))))

(buffers:define-layer spot-faces)

(test "a click right of a line ending in text with a mark of its own lands at the line's end"
  (let ([b (show! "first\nab\x1;cd efgh\nthird\n" #f)])
    (buffers:add-span! (buffers:layer b spot-faces) 13 17 '((face . keyword)))
    (settle!)
    (check-equal? 17 (click-past-end! 1))))

(test "a click on an empty line lands at its start"
  (let ([b (show! "one\n\nthree\n" #f)])
    (let ([at (evaluate (format "(() => { const r = document.querySelectorAll('#view-~a .line')[1].getBoundingClientRect(); return [Math.round(r.left) + 200, Math.round((r.top + r.bottom) / 2)] })()" (id)))])
      (click-at! (vector-ref at 0) (vector-ref at 1))
      (check-equal? 5 (views:point (layout:selected-view))))))

(test "a press and its release right of a line's end name the same position"
  (let ([b (show! short-lines #f)])
    (let ([at (past-end-of 7)])
      (press-at! (vector-ref at 0) (vector-ref at 1))
      (settle!)
      (let ([pressed (views:point (layout:selected-view))])
        (release-at! (vector-ref at 0) (vector-ref at 1))
        (settle!)
        (check-equal? (list (line-end b 7) (line-end b 7)) (list pressed (views:point (layout:selected-view))))))))

(define long-lines
  (apply string-append
    (map (lambda (i) (string-append (apply string-append (map (lambda (k) (format "word~a-~a " i k)) (iota 400))) "\n")) (iota 30))))

(test "thirty clicks in lines cut into pieces land where the page's caret is, the lines wrapped or not"
  (check-equal? '(30 ()) (clicks-land long-lines #f 30))
  (check-equal? '(30 ()) (clicks-land long-lines #t 30)))

(buffers:define-kind spot-page (content nodes))
(buffers:define-kind spot-para)
(buffers:define-kind spot-word (content atom) (draw (lambda (node view) (haml (:span "a node drawn whole")))))

;; The mark of the element under a point, as the page has it.
(define (mark-at x y)
  (evaluate (format "document.elementFromPoint(~a, ~a).closest('[data-tuna-at]').getAttribute('data-tuna-at')" x y)))

(test "a click on a node drawn whole lands on the node, as its element's mark names it"
  (let ([b (buffers:make (buffers:free-name "whole")
             (spot-page '() (spot-para '() "before\n") (spot-word '()) (spot-para '() "after\n")))])
    (layout:switch-to-buffer b)
    (settle!)
    (let* ([at (evaluate (format "(() => { const r = document.querySelector('#view-~a .node.whole > *').getBoundingClientRect(); return [Math.round(r.left + r.width / 2), Math.round(r.top + r.height / 2)] })()" (id)))]
           [mark (mark-at (vector-ref at 0) (vector-ref at 1))])
      (check-equal? #\n (string-ref mark 0))
      (click-at! (vector-ref at 0) (vector-ref at 1))
      (check-equal? (string->number (substring mark 1 (string-length mark))) (views:point (layout:selected-view))))))

(define (move-to! x y)
  (test-browser:call (lambda () (cdp-call (page-session page) "Input.dispatchMouseEvent"
                                  (list (cons "type" "mouseMoved") (cons "x" x) (cons "y" y) (cons "button" "left") (cons "buttons" 1))))))

;; A point on the Kth line of the view, N characters in, by the line's own
;; boxes.
(define (point-in k n)
  (evaluate
    (format (string-append
              "(() => { const l = document.querySelectorAll('#view-~a .line')[~a]; const w = document.createTreeWalker(l, NodeFilter.SHOW_TEXT);"
              " let t = w.nextNode(), left = ~a; while (t && t.data.length <= left) { left -= t.data.length; t = w.nextNode() }"
              " const r = document.createRange(); r.setStart(t, left); r.setEnd(t, left + 1); const b = r.getBoundingClientRect();"
              " return [Math.round(b.left + b.width / 2), Math.round(b.top + b.height / 2)] })()")
            (id) k n)))

(test "a drag selects from the character pressed to the one released on"
  (let ([b (show! short-lines #f)])
    (let ([from (point-in 3 2)] [to (point-in 6 5)])
      (let ([want-mark (apply mark-position (vector->list (caret-at (vector-ref from 0) (vector-ref from 1))))]
            [want-point (apply mark-position (vector->list (caret-at (vector-ref to 0) (vector-ref to 1))))])
        (press-at! (vector-ref from 0) (vector-ref from 1))
        (do ([i 1 (+ i 1)]) ((> i 5))
          (move-to! (exact (round (+ (vector-ref from 0) (* i (/ (- (vector-ref to 0) (vector-ref from 0)) 5)))))
                    (exact (round (+ (vector-ref from 1) (* i (/ (- (vector-ref to 1) (vector-ref from 1)) 5)))))))
        (release-at! (vector-ref to 0) (vector-ref to 1))
        (settle!)
        (check-equal? (list want-mark want-point) (list (views:mark (layout:selected-view)) (views:point (layout:selected-view))))))))

(define (view-box)
  (evaluate (format "(() => { const r = document.getElementById('view-~a').getBoundingClientRect(); return [r.left, r.top, r.width, r.height] })()" (id))))

(test "a selection dragged past the view's bottom edge grows a row a tick while the pointer stays out, and stops when it comes back"
  (let* ([b (show! (apply string-append (map (lambda (i) (format "line ~a of short text\n" i)) (iota 300))) #f)]
         [doc (buffers:document b)] [box (view-box)]
         [from (point-in 2 3)] [mark (apply mark-position (vector->list (caret-at (vector-ref from 0) (vector-ref from 1))))]
         [line (lambda () (document:line doc (views:point (layout:selected-view))))])
    (press-at! (vector-ref from 0) (vector-ref from 1))
    (move-to! (vector-ref from 0) (+ (vector-ref from 1) 30))
    (move-to! (vector-ref from 0) (exact (round (+ (vector-ref box 1) (vector-ref box 3) 20))))
    (let ([out-at (begin (settle!) (line))])
      (test-runner:wait-until (lambda () (>= (line) (+ out-at 5))))
      (let ([back (vector (exact (round (+ (vector-ref box 0) 60))) (exact (round (+ (vector-ref box 1) (/ (vector-ref box 3) 2)))))])
        (move-to! (vector-ref back 0) (vector-ref back 1))
        (settle!)
        (let ([stopped (views:point (layout:selected-view))])
          ;; Five ticks' time with the pointer back in the view.
          (evaluate "new Promise((done) => setTimeout(() => done(true), 500))")
          (check-equal? stopped (views:point (layout:selected-view)))
          (release-at! (vector-ref back 0) (vector-ref back 1))
          (settle!)
          (check-equal? mark (views:mark (layout:selected-view))))))))

;; With the button held and the pointer still, the point stays where the
;; last move put it for five ticks' time.
(define (held-still?)
  (let ([before (views:point (layout:selected-view))])
    (evaluate "new Promise((done) => setTimeout(() => done(true), 500))")
    (= before (views:point (layout:selected-view)))))

(test "a drag wholly inside the view moves no row by itself"
  (show! short-lines #f)
  (let ([from (point-in 2 3)] [to (point-in 8 5)])
    (press-at! (vector-ref from 0) (vector-ref from 1))
    (move-to! (vector-ref from 0) (+ (vector-ref from 1) 10))
    (move-to! (vector-ref to 0) (vector-ref to 1))
    (settle!)
    (check (held-still?))
    (release-at! (vector-ref to 0) (vector-ref to 1))
    (settle!)))

(test "a drag that leaves a marked block inside the view, still in the view, moves no row by itself"
  (let ([b (buffers:make (buffers:free-name "whole")
             (spot-page '() (spot-para '() "before\n") (spot-word '()) (spot-para '() "after\nand more\nand more\n")))])
    (layout:switch-to-buffer b)
    (settle!)
    (let* ([word (evaluate (format "(() => { const r = document.querySelector('#view-~a .node.whole > *').getBoundingClientRect(); return [Math.round(r.left + 4), Math.round(r.top + r.height / 2), Math.round(r.bottom)] })()" (id)))]
           [x (vector-ref word 0)])
      (press-at! x (vector-ref word 1))
      (move-to! x (+ (vector-ref word 2) 10))
      (move-to! x (+ (vector-ref word 2) 30))
      (settle!)
      (check (held-still?))
      (release-at! x (+ (vector-ref word 2) 30))
      (settle!))))

(test "a selection dragged past the view's top edge grows a row a tick upwards"
  (let* ([b (show! (apply string-append (map (lambda (i) (format "line ~a of short text\n" i)) (iota 300))) #f)]
         [doc (buffers:document b)] [box (view-box)]
         [line (lambda () (document:line doc (views:point (layout:selected-view))))])
    (views:set-point! (layout:selected-view) (document:line-start doc 200))
    (settle!)
    (let* ([at (vector (exact (round (+ (vector-ref box 0) 60))) (exact (round (+ (vector-ref box 1) (/ (vector-ref box 3) 2)))))]
           [start (begin (press-at! (vector-ref at 0) (vector-ref at 1)) (settle!) (line))])
      (move-to! (vector-ref at 0) (- (vector-ref at 1) 30))
      (move-to! (vector-ref at 0) (exact (round (- (vector-ref box 1) 20))))
      (test-runner:wait-until (lambda () (<= (line) (- start 20))))
      (release-at! (vector-ref at 0) (exact (round (- (vector-ref box 1) 20))))
      (settle!))))

(tables:define-table spot-name-keys "Clicks on a name.")

(define named '())

(commands:define-command (note-name)
  "Notes a click on a name."
  (set! named (cons 'name named)))

(keys:bind! spot-name-keys "<mouse-1>" note-name)

(buffers:define-kind spot-name (inline)
  (draw (lambda (node view) (haml (:span ([data-tuna-at (views:keymap-mark spot-name-keys)]) (views:draw-children view node))))))

(test "a click right of a name marked with a keymap at a line's end lands after the name's last character and runs no key of the name's; a click on the name runs it"
  (let ([b (buffers:make (buffers:free-name "names")
             (spot-page '() (spot-para '() "see " (spot-name '() "name") "\n") (spot-para '() "next\n")))])
    (layout:switch-to-buffer b)
    (settle!)
    (set! named '())
    (let ([past (past-end-of 0)] [doc (buffers:document b)])
      (press-at! (vector-ref past 0) (vector-ref past 1))
      (settle!)
      (release-at! (vector-ref past 0) (vector-ref past 1))
      (settle!)
      (check-equal? '() named)
      (check-equal? (+ (views-test/text:position-of (layout:selected-view) "name") 4) (views:point (layout:selected-view))))
    (let ([on (evaluate (format "(() => { const r = document.querySelector('#view-~a [data-tuna-at~~=\"clickable\"]').getBoundingClientRect(); return [Math.round(r.left + r.width / 2), Math.round(r.top + r.height / 2)] })()" (id)))])
      (click-at! (vector-ref on 0) (vector-ref on 1))
      (check-equal? '(name) named))))
