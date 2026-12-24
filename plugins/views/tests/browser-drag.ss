#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (web) (views) (layout) (layout-split) (buffers) (document) (tables)
        (editing) (keys) (options) (views-test settled) (views-test box) (views-test prose) (views-test previews))

(define page (test-browser:open (page-options [width 1000] [height 650]) views-test/previews:script))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define shown-view (make-parameter #f))

(define (view) (or (shown-view) (layout:selected-view)))

(define (settle!) (views-test/settled:settle! page (views:id (view))))

(define (delay! ms) (views-test/previews:delay! page ms))

(define (wait-for-inputs!) (views-test/previews:wait-for-inputs! page (view)))

(define (show! b)
  (layout:switch-to-buffer b)
  (views:set-mark! (view) #f)
  (views:set-point! (view) 1)
  (test-browser:wait-for-applied page)
  (evaluate "document.fonts.ready.then(() => true)")
  (settle!))

;; Each frame of a drag is kept as the number of the last pointer input
;; posted, that of the last ended, the place the input names, the page's
;; point, and how far down its caret stands from where the pointer was.
(evaluate
  (string-append
    "(async () => { const layer = await import('views-layer'); let mouse = null; let last = null; window.__frames = []; window.__dragging = false;"
    " window.addEventListener('mousemove', (e) => { mouse = [e.clientX, e.clientY]; }, { capture: true });"
    " document.addEventListener('tuna-post', (e) => { const item = e.detail.event; if (item?.type === 'pointer') last = { item, mouse }; }, { capture: true });"
    " const host = () => document.querySelector('.view-lines[contenteditable=\"true\"]').parentElement;"
    " window.__shown = () => { const c = layer.displayed(host())?.cursor;"
    "   if (c !== undefined) return [c.point, c.mark === null || c.mark === c.point ? false : c.mark];"
    "   const [mark, point] = JSON.parse(host().getAttribute('selection')); return [point, mark === point ? false : mark]; };"
    " const frame = () => { requestAnimationFrame(frame); if (!window.__dragging || last?.item.action !== 'move') return;"
    "   const named = /^t(\\d+)$/.exec(last.item.caret?.[0] ?? ''); const caret = caretOf(host())?.getBoundingClientRect();"
    "   window.__frames.push([last.item.n, layer.endedInput(), named === null ? null : +named[1] + last.item.caret[1], window.__shown()[0],"
    "     caret == null ? 1e6 : Math.abs((caret.top + caret.bottom) / 2 - last.mouse[1])]); };"
    " requestAnimationFrame(frame); return true; })()"))

(define (shown) (evaluate "window.__shown()"))

(define mouse!
  (case-lambda
    [(type at) (mouse! type at (if (string=? type "mouseReleased") 0 1))]
    [(type at buttons) (mouse! type at buttons 1)]
    [(type at buttons clicks)
     (test-browser:call
       (lambda ()
         (cdp-call (page-session page) "Input.dispatchMouseEvent"
           (list (cons "type" type) (cons "x" (inexact (car at))) (cons "y" (inexact (cadr at))) (cons "button" "left")
                 (cons "buttons" buttons) (cons "clickCount" clicks)))))]))

(define (frame!) (evaluate "new Promise((done) => requestAnimationFrame(() => done(true)))"))

;; A move is told at most every 32 ms.
(define (told!) (do ([k 0 (+ k 1)]) ((= k 4)) (frame!)))

(define (corner)
  (vector->list (evaluate (format "(() => { const r = document.querySelector('#view-~a .view-lines').getBoundingClientRect(); return [r.left, r.top]; })()" (views:id (view))))))

(define (along from to steps)
  (map (lambda (k) (map (lambda (a z) (+ a (* (- z a) (/ (+ k 1) steps)))) from to)) (iota steps)))

(define (region) (vector (views:point (view)) (or (views:mark (view)) #f)))

(define prose (buffers:make (buffers:free-name "prose") (views-test/prose:text 120)))

(test "a drag down over wrapped rows, past lines' ends and back up shows its end at the pointer in every frame, long before Tuna has it, and ends where Tuna puts it"
  (show! prose)
  (delay! 500)
  (let* ([o (corner)] [at (lambda (x y) (list (+ (car o) x) (+ (cadr o) y)))]
         [turns (list (at 40 30.5) (at 300 330.25) (at 60 200.75) (at 900 420.5) (at 100 90.25))])
    (mouse! "mouseMoved" (car turns))
    (mouse! "mousePressed" (car turns))
    (evaluate "(window.__dragging = true)")
    (for-each (lambda (from to) (for-each (lambda (p) (mouse! "mouseMoved" p) (frame!)) (along from to 50)))
      (list-head turns 4) (cdr turns))
    (told!)
    (evaluate "(window.__dragging = false)")
    (let ([frames (map vector->list (vector->list (evaluate "window.__frames.splice(0)")))] [end (shown)])
      (check (> (length frames) 100))
      (check-equal? '() (filter (lambda (f) (not (caddr f))) frames))
      (check-equal? '() (filter (lambda (f) (not (eqv? (caddr f) (cadddr f)))) frames))
      ;; At a wrapped row's end the caret stands on the next row.
      (check-equal? '() (filter (lambda (f) (> (list-ref f 4) 32)) frames))
      (check (> (length (filter (lambda (f) (< (cadr f) (car f))) frames)) (* 9/10 (length frames))))
      (mouse! "mouseReleased" (list-ref turns 4))
      (check-equal? end (shown))
      (wait-for-inputs!)
      (delay! 0)
      (check-equal? end (region))
      (check-equal? end (shown)))))

(define (relay js) (evaluate (string-append "window.__relay." js)))

(define (waiting) (evaluate "window.__relay.held.length"))

(test "a drag of over 150 moves shows its end at the pointer in every frame, with none of them sent and while a few at a time are, and ends where Tuna puts it"
  (show! prose)
  (relay "hold('^.\"event\"')")
  (let* ([o (corner)] [at (lambda (x y) (list (+ (car o) x) (+ (cadr o) y)))]
         [turns (list (at 40 30.5) (at 700 420.5) (at 60 60.25) (at 800 330.75) (at 90 440.5))]
         [moves (lambda (from to each!)
                  (for-each (lambda (p) (mouse! "mouseMoved" p) (frame!) (frame!) (frame!) (each!)) (along from to 80)))])
    (define (send-some!) (do ([k 0 (+ k 1)]) ((or (= k 2) (= 0 (waiting)))) (relay "send(0)")))
    (mouse! "mouseMoved" (car turns))
    (mouse! "mousePressed" (car turns))
    (evaluate "(window.__dragging = true)")
    (for-each (lambda (from to) (moves from to void)) (list-head turns 3) (list-head (cdr turns) 3))
    (check (> (waiting) 150))
    (moves (list-ref turns 3) (list-ref turns 4) send-some!)
    (told!)
    (evaluate "(window.__dragging = false)")
    (check (> (waiting) 64))
    (let ([frames (map vector->list (vector->list (evaluate "window.__frames.splice(0)")))] [end (shown)])
      (check (< 0 (cadr (car (reverse frames)))))
      (check-equal? '() (filter (lambda (f) (not (and (caddr f) (eqv? (caddr f) (cadddr f))))) frames))
      (mouse! "mouseReleased" (list-ref turns 4))
      (check-equal? end (shown))
      (relay "hold(null)")
      (let loop () (when (> (waiting) 0) (relay "send(0)") (loop)))
      (wait-for-inputs!)
      (check-equal? end (region))
      (check-equal? end (shown)))))

(define (char-at line k)
  (vector->list
    (evaluate
      (format (string-append "(() => { const line = document.querySelectorAll('#view-~a .line')[~a]; const w = document.createTreeWalker(line, NodeFilter.SHOW_TEXT);"
                             " let k = ~a; let t = w.nextNode(); while (t.parentElement.closest('.view-gutter') !== null || k >= t.data.length) { if (t.parentElement.closest('.view-gutter') === null) k -= t.data.length; t = w.nextNode(); }"
                             " const r = document.createRange(); r.setStart(t, k); r.setEnd(t, k + 1); const b = r.getBoundingClientRect(); return [b.left + 1, (b.top + b.bottom) / 2]; })()")
              (views:id (view)) line k))))

(define (middle-of selector)
  (vector->list (evaluate (format "(() => { const r = document.querySelector(~s).getBoundingClientRect(); return [(r.left + r.right) / 2, (r.top + r.bottom) / 2]; })()" selector))))

;; What each place after the press shows, read by READ once the move to it
;; is told.
(define (drag! points read)
  (mouse! "mouseMoved" (car points))
  (mouse! "mousePressed" (car points))
  (let loop ([points (cdr points)] [seen '()])
    (mouse! "mouseMoved" (car points))
    (told!)
    (let ([seen (cons (read) seen)])
      (if (pair? (cdr points))
          (loop (cdr points) seen)
          (begin
            (mouse! "mouseReleased" (car points))
            (reverse seen))))))

(define (check-drag! b points)
  (show! b)
  (let ([points (points)])
    (delay! 500)
    (let ([at-once (drag! points shown)])
      (wait-for-inputs!)
      (delay! 0)
      (let ([end (region)])
        (show! b)
        (check-equal? (drag! points (lambda () (wait-for-inputs!) (region))) at-once)
        (check-equal? (region) end)))))

(define numbered (buffers:make (buffers:free-name "numbered") "first line\nsecond line\nthird line\nfourth line\n"))

(define (numbers v c start end)
  (and (eq? (views:buffer v) numbered)
       (let ([doc (buffers:document numbered)])
         (map (lambda (k) (list (document:line-start doc k) (number->string k))) '(1 2 3 4)))))

(test "a drag over the gutter goes to that line's start at once, as in Tuna, and on from there"
  (tables:set! views:gutter-sources numbers (views:gutter-column 10 "numbers" 3))
  (check-drag! numbered
    (lambda ()
      (list (char-at 0 3) (char-at 1 4) (middle-of ".line:nth-of-type(3) .view-gutter-cell") (char-at 2 5) (char-at 3 2))))
  (tables:remove! views:gutter-sources numbers))

(tables:define-table clicked-keys "Keys of text a test clicks.")
(keys:bind! clicked-keys "<mouse-1>" keys:ignore)
(keys:bind! clicked-keys "<down-mouse-1>" keys:ignore)
(buffers:define-layer clicked (keymap clicked-keys))

(test "a drag over text with a keymap of its own shows at once, as Tuna moves it there too"
  (buffers:add-span! (buffers:layer numbered clicked) (document:line-start (buffers:document numbered) 2) (+ (document:line-start (buffers:document numbered) 2) 6) '())
  (check-drag! numbered (lambda () (list (char-at 0 3) (char-at 1 4) (char-at 2 5) (char-at 1 2)))))

(test "a drag over another view leaves the region as it is, as Tuna does, and shows where it comes back at once"
  (show! numbered)
  (let ([here (view)])
    (test-browser:press! page "C-x 3")
    (test-browser:wait-for-applied page)
    (check-drag! numbered
      (lambda ()
        (let ([over (middle-of (format "#view-~a" (views:id (car (remq here (views:showing numbered))))))] [text (char-at 1 5)])
          (list (char-at 0 3) text (list (car over) (cadr text)) (list (+ (car over) 20) (cadr text)) (char-at 2 4)))))
    (check (eq? here (view)))
    (test-browser:press! page "C-x 1")))

;; A view beside the selected one, with each place in it as a point for the
;; mouse.
(define (beside! run)
  (show! numbered)
  (let ([here (view)])
    (test-browser:press! page "C-x 3")
    (test-browser:wait-for-applied page)
    (let ([there (car (remq here (views:showing numbered)))])
      (views:set-point! there 1)
      (test-browser:wait-for-applied page)
      (delay! 500)
      (parameterize ([shown-view there]) (run there))
      (delay! 0)
      (layout:select! here)
      (test-browser:press! page "C-x 1"))))

(define (place line column) (+ (max 1 (document:line-start (buffers:document numbered) line)) column))

(define (wait-for-selection! v) (test-runner:wait-until (lambda () (eq? v (evaluate-view)))))

(define (evaluate-view)
  (views:find (string->number (evaluate "document.querySelector('.view-lines[contenteditable=\"true\"]').parentElement.dataset.view"))))

(define (check-shown-there v)
  (wait-for-selection! v)
  ;; What was told before that screen ends with a later one.
  (for-each
    (lambda (line column)
      (mouse! "mouseMoved" (char-at (- line 1) column))
      (told!)
      (check-equal? (vector (place line column) (place 1 3)) (shown)))
    '(3 4 2 3) '(5 2 1 3)))

(test "a drag begun in a view that is not selected shows at once from the screen that selects the view, and ends where Tuna puts it"
  (beside!
    (lambda (there)
      (mouse! "mouseMoved" (char-at 0 3))
      (mouse! "mousePressed" (char-at 0 3))
      (mouse! "mouseMoved" (char-at 1 4))
      (told!)
      (check-shown-there there)
      (mouse! "mouseReleased" (char-at 2 3))
      (let ([end (shown)])
        (wait-for-inputs!)
        (check-equal? (vector (place 3 3) (place 1 3)) end)
        (check-equal? end (region))))))

(test "a press in a view not selected, released before the screen that selects it comes, leaves no drag on"
  (beside!
    (lambda (there)
      (mouse! "mouseMoved" (char-at 0 3))
      (mouse! "mousePressed" (char-at 0 3))
      (mouse! "mouseReleased" (char-at 0 3))
      (wait-for-selection! there)
      (mouse! "mouseMoved" (char-at 2 5) 0)
      (told!)
      (check-equal? (vector (place 1 3) #f) (shown))
      (wait-for-inputs!)
      (check-equal? (vector (place 1 3) #f) (region)))))

(test "a drag begun behind a key the page could not show shows at once from the screen that ends both"
  (show! numbered)
  (delay! 500)
  (evaluate "(document.activeElement.dispatchEvent(new KeyboardEvent('keydown', { key: 'l', code: 'KeyL', ctrlKey: true, bubbles: true, cancelable: true })), true)")
  (mouse! "mouseMoved" (char-at 0 3))
  (mouse! "mousePressed" (char-at 0 3))
  (mouse! "mouseMoved" (char-at 1 4))
  (told!)
  (check-equal? (vector 1 #f) (shown))
  (test-runner:wait-until (lambda () (not (equal? (vector 1 #f) (shown)))))
  (mouse! "mouseMoved" (char-at 2 5))
  (told!)
  (check-equal? (vector (place 3 5) (place 1 3)) (shown))
  (mouse! "mouseReleased" (char-at 2 5))
  (wait-for-inputs!)
  (delay! 0)
  (check-equal? (vector (place 3 5) (place 1 3)) (region)))

(test "a drag after a double click, by words, shows only what Tuna has done"
  (show! numbered)
  (delay! 500)
  (mouse! "mouseMoved" (char-at 0 1))
  (mouse! "mousePressed" (char-at 0 1))
  (mouse! "mouseReleased" (char-at 0 1))
  (mouse! "mousePressed" (char-at 0 1) 1 2)
  (told!)
  (wait-for-inputs!)
  (let loop ([points (list (char-at 1 3) (char-at 2 3))])
    (when (pair? points)
      (let ([was (shown)])
        (check-equal? (region) was)
        (mouse! "mouseMoved" (car points) 1 2)
        (told!)
        (check-equal? was (shown))
        (wait-for-inputs!)
        (loop (cdr points)))))
  (mouse! "mouseReleased" (char-at 2 3) 0 2)
  (wait-for-inputs!)
  (delay! 0)
  (check-equal? (vector (place 3 5) 1) (region)))

(define escaped (buffers:make (buffers:free-name "escaped") "first line\nab\x1;\x1;\x1;cd\nthird line\nfourth line\n"))

(test "after a move the page cannot place, over an escape, a drag shows at once again as soon as Tuna has run it, with the button still down"
  (show! escaped)
  (let ([press (char-at 0 3)] [over (char-at 1 5)] [on (char-at 2 4)] [further (char-at 3 2)])
    (delay! 500)
    (mouse! "mouseMoved" press)
    (mouse! "mousePressed" press)
    (mouse! "mouseMoved" over)
    (told!)
    (wait-for-inputs!)
    (for-each
      (lambda (p to)
        (mouse! "mouseMoved" p)
        (told!)
        (check-equal? (vector to 4) (shown)))
      (list on further) (list (+ (document:line-start (buffers:document escaped) 3) 4) (+ (document:line-start (buffers:document escaped) 4) 2)))
    (mouse! "mouseReleased" further)
    (let ([end (shown)])
      (wait-for-inputs!)
      (delay! 0)
      (check-equal? end (region)))))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
