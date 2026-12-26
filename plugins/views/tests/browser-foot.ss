#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (document) (options) (editing) (isearch) (haml) (ask)
        (views-test settled) (views-test box) (views-test previews) (views-test text) (views-test carets) (views-test reader))

(define page (test-browser:open (page-options [width 1000] [height 600] [color-scheme (color-scheme light)]) views-test/previews:script))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(options:set! ask:message-writer (lambda (message) (void)))

(buffers:define-kind foot-page (content nodes))
(buffers:define-kind foot-log)
(buffers:define-kind foot-group (content nodes))
(buffers:define-kind foot-entry (draw (lambda (node view) (haml (:div ([style "border: 1px solid; margin: 4px; padding: 6px"]) (views:draw-children view node))))))

(buffers:define-kind foot-picture (content atom)
  (draw (lambda (node view) (haml (:div ([style "inline-size: 60px; block-size: 50px; background: gray"]))))))

(define v (layout:selected-view))

(define (settle!) (views-test/settled:settle! page (views:id v)))

(define (view-js expression)
  (evaluate (format "(() => { const view = document.getElementById('view-~a'); const box = scrollBox(view); const foot = view.shadowRoot.getElementById('foot'); return ~a; })()"
                    (views:id v) expression)))

;; A log of LINES lines and, last, an entry with TEXT, where the foot
;; starts. A block's last newline is its own, and no cursor stands past
;; it.
(define (show! lines text)
  (let ([b (buffers:make (buffers:free-name "log")
             (foot-page '() (foot-log '() (views-test/text:lines lines)) (foot-entry '() (string-append text "\n"))))])
    (buffers:with-buffer b (options:set-local! views:foot-start entry-start views:tail #f))
    (layout:switch-to-buffer b)
    (set-point! (end))
    b))

(define (last-node doc) (document:enclosing doc (- (document:length doc) 2)))

(define (entry-start view) (document:node-start (last-node (buffers:document (views:buffer view)))))

(define (end) (- (document:node-end (last-node (buffers:document (views:buffer v)))) 2))
(define (start) (+ (entry-start v) 1))

(define (set-point! p) (views:set-point! v p) (settle!))

(define (press! . keys) (for-each (lambda (k) (test-browser:press! page k)) keys) (settle!))

(define (at-end?) (view-js "box.scrollTop >= box.scrollHeight - box.clientHeight - 1"))
(define (to-end!) (evaluate (format "(() => { const box = scrollBox(document.getElementById('view-~a')); box.scrollTop = box.scrollHeight; return true; })()" (views:id v))) (settle!))

(define (caret-shown?) (let ([c (views-test/previews:caret page v)]) (and c (vector-ref c 2))))

(define (offset) (view-js "box.scrollTop"))

;; Where the last row above the foot ends, from the top of the foot.
(define (gap) (view-js "[...view.children[1].querySelectorAll('.line')].at(-1).getBoundingClientRect().bottom - foot.getBoundingClientRect().top"))

(define (wheel-at! where dx dy)
  (let ([at (view-js (format "(() => { const r = ~a.getBoundingClientRect(); return [r.left + 60, (r.top + r.bottom) / 2]; })()" where))])
    (test-browser:call (lambda () (page-wheel! page (make-point (vector-ref at 0) (vector-ref at 1)) dx dy)))
    (evaluate "new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(() => done(true))))")
    (settle!)))

(test "the foot lies under the part that scrolls, as tall as its rows, and no caret or row of it shows above"
  (show! 300 "typed")
  (check-equal? #t (view-js "Math.abs(foot.getBoundingClientRect().top - box.getBoundingClientRect().bottom) < 1 && Math.abs(foot.getBoundingClientRect().bottom - view.getBoundingClientRect().bottom) < 1"))
  (check-equal? #t (view-js "foot.scrollHeight === foot.clientHeight && foot.clientHeight < 80"))
  (check-equal? #t (view-js "box.clientWidth === foot.clientWidth"))
  (check (caret-shown?))
  (check-equal? #t (view-js "foot.part.contains('foot')"))
  (check-equal? 1 (length (test-browser:call (lambda () (views-test/box:carets page (views:id v)))))))

(test "a place in the foot of a view that tails keeps its page at the end as text comes, after a hand had left it"
  (let ([b (show! 300 "typed")])
    (define (add!)
      (let ([at (- (document:node-end (document:token (buffers:document b) 1)) 1)])
        (buffers:splice! b at at (document:from-datum "one\ntwo\nthree\n")))
      (test-browser:wait-for-applied page)
      (settle!))
    (buffers:with-buffer b (options:set-local! views:tail #t))
    (to-end!)
    (wheel-at! "box" 0 -500)
    (check (not (at-end?)))
    (views:place! v (end) (views:edge end))
    (settle!)
    (check (at-end?))
    (add!)
    (check (at-end?))))

(test "a view without a foot has no box for one"
  (let ([b (show! 300 "typed")])
    (buffers:with-buffer b (options:set-local! views:foot-start #f))
    (settle!)
    (check-equal? #f (view-js "foot !== null"))
    (buffers:with-buffer b (options:set-local! views:foot-start entry-start))
    (settle!)
    (check-equal? #t (view-js "foot !== null"))))

(test "typing in the foot leaves the part above where a reader put it, at its middle"
  (show! 3000 "")
  (wheel-at! "box" 0 5000)
  (let ([before (offset)])
    (check (> before 4000))
    (press! "h" "e" "l" "l" "o" "RET" "x")
    (check-equal? before (offset))
    (check-equal? "hello\nx" (buffers:text-between (buffers:document (views:buffer v)) (start) (end)))
    (check (caret-shown?))))

(test "a view at its end stays there as the foot grows and shrinks, and one elsewhere keeps its top row"
  (show! 300 "")
  (to-end!)
  (check (at-end?))
  (press! "RET" "RET" "RET" "RET")
  (check (at-end?))
  (check (< (abs (gap)) 20))
  (press! "DEL" "DEL" "DEL")
  (check (at-end?)))

(test "a view that shows all of its rows and then no longer has room for them shows the last"
  (show! 28 "")
  (check-equal? #t (view-js "box.scrollHeight === box.clientHeight"))
  (press! "RET" "RET" "RET" "RET" "RET" "RET" "RET")
  (check (> (offset) 0))
  (check (at-end?)))

(test "the foot grows to two fifths of the view, or what a stylesheet says, and then scrolls with the cursor in sight"
  (show! 300 (apply string-append (map (lambda (i) (format "row ~a\n" i)) (iota 60))))
  (check-equal? #t (view-js "Math.abs(foot.offsetHeight - 0.4 * view.clientHeight) < 1.5"))
  (check (caret-shown?))
  (set-point! (start))
  (check (caret-shown?))
  (evaluate "(document.documentElement.style.setProperty('--views-foot-size', '25%'), true)")
  (press! "C-f")
  (check-equal? #t (view-js "Math.abs(foot.offsetHeight - 0.25 * view.clientHeight) < 1.5"))
  (evaluate "(document.documentElement.style.removeProperty('--views-foot-size'), true)")
  (settle!))

(define (show-in-foot! datum foot)
  (let ([b (buffers:make (buffers:free-name "nodes") datum)])
    (buffers:with-buffer b (options:set-local! views:foot-start foot))
    (layout:switch-to-buffer b)
    b))

;; The lines on whose first position the caret is not painted.
(define (lines-without-caret lines)
  (filter (lambda (n)
            (set-point! (views-test/text:row-start v n))
            (not (equal? #t (view-js (format "(() => { const c = caretOf(view); if (c === null) return false; const r = c.getBoundingClientRect(); const l = view.querySelector('[data-tuna-at~~=\"t~a\"][data-tuna-row]').getBoundingClientRect(); return r.top < l.bottom && r.bottom > l.top; })()"
                                             (views:point v))))))
          lines))

(test "every row shows the cursor on it where the foot starts inside nodes that hold rows above it"
  (show-in-foot! (foot-page '() (foot-group '() (foot-entry '() (views-test/text:lines 4)) (foot-group '() (foot-entry '() (views-test/text:lines 8)))))
                 (lambda (view) (document:line-start (buffers:document (views:buffer view)) 11)))
  (check-equal? '() (lines-without-caret (map (lambda (i) (+ i 1)) (iota 12))))
  (show-in-foot! (foot-page '() (foot-log '() (views-test/text:lines 3)) (foot-entry '() (views-test/text:lines 205))) entry-start)
  (check-equal? '() (lines-without-caret '(1 2 3 4 5 6 7 8 9 10 100 208))))

(test "a cursor on a picture in a foot that scrolls is brought into sight, and left there by a hand"
  (let ([b (show-in-foot! (foot-page '() (foot-log '() (views-test/text:lines 100)) (foot-group '() (foot-picture '()) (foot-entry '() (views-test/text:lines 60)) (foot-picture '())))
                          (lambda (view) (views-test/text:line-start view 101)))]
        [shown? (lambda () (view-js "(() => { const r = foot.getBoundingClientRect(); const p = view.querySelector('.at-cursor.primary > *').getBoundingClientRect(); return p.top >= r.top - 1 && p.bottom <= r.bottom + 1; })()"))]
        [picture (lambda (p step) (let loop ([p p]) (let ([t (document:token (buffers:document (views:buffer v)) p)]) (if (and (document:node? t) (document:atom? t)) p (loop (+ p step))))))])
    (settle!)
    (set-point! (picture (- (document:length (buffers:document b)) 1) -1))
    (check (> (view-js "foot.scrollTop") 500))
    (check (shown?))
    (set-point! (picture 1 1))
    (check (shown?))
    (wheel-at! "foot" 0 600)
    (check (not (shown?)))
    (buffers:insert! b 2 "x")
    (settle!)
    (check (not (shown?)))))

(show! 300 (apply string-append (map (lambda (i) (format "row ~a\n" i)) (iota 60))))

(test "a hand scrolls the foot past the cursor, which the next move brings back"
  (set-point! (end))
  (let ([before (offset)])
    (wheel-at! "foot" 0 -2000)
    (check (not (caret-shown?)))
    (check-equal? before (offset)))
  (press! "C-b")
  (check (caret-shown?)))

(test "a wheel over a foot with nothing to scroll scrolls the part above"
  (show! 3000 "typed")
  (wheel-at! "foot" 0 900)
  (check (< 700 (offset) 1100))
  (check-equal? (end) (views:point v))
  (wheel-at! "foot" 0 -300)
  (check (< 400 (offset) 800)))

(test "a page's step from the foot scrolls the part above and leaves the cursor"
  (show! 3000 "typed")
  (press! "C-v" "C-v")
  (let ([down (offset)])
    (check (> down 500))
    (press! "M-v")
    (check (< 0 (offset) down)))
  (check-equal? (end) (views:point v))
  (press! "C-l")
  (check (at-end?))
  (check-equal? (end) (views:point v)))

(define across 0)

(define (row-of-point) (document:line (buffers:document (views:buffer v)) (views:point v)))

(test "moving up from the foot's first row goes to the last row above, whether it shows or not, and down goes back"
  (show! 300 "one\ntwo")
  (to-end!)
  (set-point! (+ (start) 2))
  (set! across (vector-ref (views-test/previews:caret page v) 0))
  (press! "C-p")
  (check-equal? 300 (row-of-point))
  (check (< (abs (- (vector-ref (views-test/previews:caret page v) 0) across)) 6))
  (check (caret-shown?))
  (press! "C-n")
  (check-equal? (+ (start) 2) (views:point v))
  (wheel-at! "box" 0 -100000)
  (check-equal? 0 (offset))
  (press! "C-p")
  (check-equal? 300 (row-of-point))
  (check (caret-shown?))
  (check (at-end?))
  (press! "C-u" "3" "C-n")
  (check-equal? (+ (start) 6) (views:point v)))

(test "a row motion crosses from a line too long to draw whole into the foot and back"
  (let ([b (show! 5 "one")])
    (buffers:insert! b (- (entry-start v) 2) (make-string 6000 #\x))
    (settle!)
    (set-point! (- (entry-start v) 3))
    (press! "C-n")
    (check (<= (start) (views:point v) (end)))
    (press! "C-p")
    (check-equal? #\x (document:token (buffers:document b) (views:point v)))))

(test "characters, words and lines typed or moved past the boundary go where Tuna says"
  (show! 30 "one two")
  (set-point! (start))
  (press! "C-b")
  (check (< (views:point v) (entry-start v)))
  (press! "C-f")
  (check-equal? (start) (views:point v))
  (press! "M-b")
  (check (< (views:point v) (entry-start v)))
  (press! "M-f" "M-f")
  (check-equal? (+ (start) 3) (views:point v)))

(define (region) (evaluate "[...(CSS.highlights.get('views-region') ?? [])].map((r) => r.toString())"))

(test "a selection spans both parts, by keys and by a drag"
  (show! 300 "typed")
  (to-end!)
  (set-point! (+ (start) 3))
  (press! "C-@" "C-p" "C-p")
  (check-equal? '#("line 300" "typ") (let ([r (vector->list (region))]) (list->vector (cdr r))))
  (check-equal? "299" (let ([s (vector-ref (region) 0)]) (substring s (- (string-length s) 3) (string-length s))))
  (press! "C-g")
  (let* ([at (lambda (js) (let ([r (view-js js)]) (make-point (vector-ref r 0) (vector-ref r 1))))]
         [from (at "(() => { const r = [...view.children[1].querySelectorAll('.line')].at(-3).getBoundingClientRect(); return [r.left + 30, r.top + 8]; })()")]
         [to (at "(() => { const r = view.children[3].querySelector('.line').getBoundingClientRect(); return [r.left + 20, r.top + 8]; })()")])
    (test-browser:call (lambda () (page-drag! page from to)))
    (settle!)
    (check (<= (start) (views:point v) (end)))
    (check (< (views:mark v) (entry-start v)))))

(test "a search from the foot goes to a match above and shows it, and goes on into the foot"
  (show! 300 "line 299 again")
  (to-end!)
  (set-point! (start))
  (press! "C-r" "2" "9" "9" "RET")
  (check-equal? 299 (row-of-point))
  (check (caret-shown?))
  (set-point! 1)
  (press! "C-s" "2" "9" "9" "C-s" "RET")
  (check (< (start) (views:point v) (end)))
  (check (caret-shown?)))

(test "undo in the foot shows the cursor there and leaves the part above where it was"
  (show! 3000 "")
  (wheel-at! "box" 0 3000)
  (let ([before (offset)])
    (press! "a" "b" "RET" "c")
    (press! "C-/")
    (check (< (- (end) (start)) 4))
    (check-equal? before (offset))
    (check (caret-shown?))))
