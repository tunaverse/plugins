#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (web) (views) (layout) (buffers) (document)
        (editing) (undo) (echo-area) (options) (tables) (web-test relay) (views-test settled) (views-test box) (views-test reader)
        (views-test prose))

(define early
  (string-append web-test/relay:script
    ";(() => { window.__errors = []; window.addEventListener('error', (e) => window.__errors.push(String(e.message))); })();"
    views-test/reader:script))

(define page (test-browser:open (page-options [width 700] [height 600]) early))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(buffers:define-layer hidden)

(tables:set! views:span-properties 'unlaid (lambda (v) (list (cons "style" "display: none"))))

(define b (buffers:make (buffers:free-name "prose") (views-test/prose:text 400)))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define id (views:id v))

(define doc (buffers:document b))

(define (settle!) (views-test/settled:settle! page id))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (source) (views-test/reader:plain b))

(define (line-start n) (document:line-start doc n))

(define (points) (map views:cursor-point (views:cursors v)))

(define (text-now) (document:text (buffers:document b)))

(define (places) (map (lambda (c) (list (views:cursor-point c) (views:cursor-side c))) (views:cursors v)))

(define (relay js) (evaluate (string-append "window.__relay." js)))

(define (held) (vector->list (relay "bodies()")))

(define (wait-held n) (test-runner:wait-until (lambda () (= n (length (held)))) held))

(define (posts) (evaluate "window.__relay.log.length"))

;; The answers to questions the page has posted since FROM, held ones
;; among them, in the order made.
(define (answers-since from)
  (filter (lambda (item) (and item (field item "q")))
          (map (lambda (body) (field (string->json body) "report"))
               (vector->list (evaluate (format "window.__relay.log.slice(~a)" from))))))

(define (key! key code)
  (evaluate (format "document.body.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: '~a', code: '~a' }))" key code)))

(define (view-js expression)
  (evaluate (format "(() => { const view = document.getElementById('view-~a'); return ~a; })()" id expression)))

;; Where the reader lands a cursor: its position and side.
(define (read-move pos side goal rows)
  (let ([r (evaluate (views-test/reader:call "move" id (source) pos side (or goal 'null) rows))])
    (and (pair? r) (list (field r "pos") (field r "side")))))

;; The view shows the rows around a position in its own lines, so the
;; reader reads them where the reader sees them.
(define (show! pos)
  (views:place! v pos (views:edge center))
  (test-browser:wait-for-applied page)
  (settle!))

(define (cursors! . positions)
  (relay "hold(null)")
  (for-each (lambda (c) (views:remove-cursor! v c)) (cdr (views:cursors v)))
  (views:set-point! v (car positions))
  (for-each (lambda (p) (views:add-cursor! v p)) (cdr positions))
  (test-browser:wait-for-applied page)
  (settle!))

(define (failure thunk)
  (map (lambda (r) (list (condition-who r) (condition-message r))) (test-runner:reports-during thunk 1)))

(settle!)

(define near (+ (line-start 2) 30))
(define far (+ (line-start 300) 30))

(define (measured)
  (view-js "[...view.children].filter((el) => el.slot === 'measure').map((el) => [el.getAttribute('data-tuna-from'), el.getAttribute('data-tuna-to'), el.querySelectorAll('[id]').length])"))

;; How far the box of each run of rows drawn to be read is from the box
;; of the view's own rows, at its left edge and in its width: text wraps
;; at the same places only in a box as wide.
(define (measured-apart)
  (view-js (string-append "(() => { const own = view.children[1].getBoundingClientRect();"
                          " return [...view.children].filter((el) => el.slot === 'measure').map((el) => { const r = el.getBoundingClientRect();"
                          "   return Math.max(Math.abs(r.left - own.left), Math.abs(r.width - own.width)); }); })()")))

(define (extents)
  (view-js (string-append "(() => { const s = scrollBox(view); const r = view.getBoundingClientRect();"
                          " const under = view.getRootNode().elementFromPoint(r.left + r.width / 2, r.top + r.height / 2);"
                          " return [s.scrollTop, s.scrollLeft, s.scrollHeight, s.scrollWidth, s.clientHeight, s.clientWidth,"
                          "   under.closest('[slot=\"measure\"]') === null, getComputedStyle(view.shadowRoot.getElementById('content')).blockSize]; })()")))

(define (far-moves! key rows)
  (cursors! near far)
  (let ([from (posts)] [before (extents)] [told (evaluate (format "window.__reportsSent(~a)" id))])
    (relay "hold('\"q\":')")
    (test-browser:press! page key)
    (wait-held 1)
    (let ([drawn (measured)] [while (extents)] [unmoved (points)] [apart (measured-apart)])
      (relay "hold(null)")
      (relay "send(0)")
      (test-runner:wait-until (lambda () (not (equal? unmoved (points)))))
      (settle!)
      (let* ([landed (places)]
             [first (begin (show! near) (read-move near 1 #f rows))]
             [second (begin (show! far) (read-move far 1 #f rows))])
        (list drawn (equal? before while) unmoved (measured) landed (list first second)
              (map (lambda (a) (field a "state")) (answers-since from))
              (and (fx> (vector-length apart) 0) (for-all (lambda (d) (< d 1/64)) (vector->list apart))))))))

(test "a cursor far from what the page shows is read in rows drawn beside the view's own, which change no extent, offset or hit, carry no id and go once the move has landed; it lands where the reader lands it once the view shows those rows"
  (let ([r (far-moves! "<down>" 1)])
    (check-equal? 1 (vector-length (list-ref r 0)))
    (check-equal? 0 (vector-ref (vector-ref (list-ref r 0) 0) 2))
    (check (list-ref r 1))
    (check-equal? (list near far) (list-ref r 2))
    (check-equal? '#() (list-ref r 3))
    (check-equal? (list-ref r 5) (list-ref r 4))
    (check-equal? '("ok") (list-ref r 6))
    (check (list-ref r 7))
    (check (not (= (car (cadr (list-ref r 4))) (+ (line-start 301) 30))))))

(test "a far cursor moved several rows up lands with the near one, each where the reader lands it"
  (let ([r (far-moves! "C-u 4 C-n" 4)])
    (check-equal? (list-ref r 5) (list-ref r 4)))
  (cursors! (+ (line-start 20) 30) far)
  (let ([from (places)])
    (test-browser:press! page "C-u 3 C-p")
    (settle!)
    (let ([landed (places)])
      (check-equal? landed
        (list (begin (show! (car (car from))) (read-move (car (car from)) 1 #f -3))
              (begin (show! far) (read-move far 1 #f -3)))))))

(test "at a width that is no whole number of pixels and with the text scaled, a far cursor still lands where the reader lands it in the view's own rows"
  (evaluate "(() => { const s = document.createElement('style'); s.id = 'narrowed'; s.textContent = 'main#screen { inline-size: calc(100vw - 13.3px) !important; }'; document.head.append(s); return true; })()")
  (views:set-text-scale! b 1)
  (test-browser:wait-for-applied page)
  (settle!)
  (check (not (integer? (view-js "scrollBox(view).getBoundingClientRect().width"))))
  (let ([r (far-moves! "C-u 2 C-n" 2)])
    (check-equal? (list-ref r 5) (list-ref r 4))
    (check (list-ref r 7)))
  (evaluate "document.getElementById('narrowed').remove() || true")
  (views:set-text-scale! b 0)
  (test-browser:wait-for-applied page)
  (settle!))

(test "a way that crosses rows laid out as none is answered short, both cursors stay, the way is drawn longer and read again; then each lands, a character typed is inserted at both, and undo takes both out"
  (let* ([single (line-start 302)]
         [spans (map (lambda (line)
                       (let ([value (list (cons 'unlaid line))])
                         (buffers:add-span! (buffers:layer b hidden) (line-start line) (- (line-start (+ line 1)) 1) value)
                         value))
                     '(303 304 305 306))])
    (cursors! near single)
    (let ([from (posts)] [text (text-now)])
      (relay "hold('\"q\":')")
      (test-browser:press! page "C-u 2 C-n")
      (wait-held 1)
      (let ([first (measured)])
        (relay "send(0)")
        (wait-held 1)
        (check-equal? (list near single) (points))
        (let ([second (measured)] [rows (lambda (m) (- (string->number (vector-ref (vector-ref m 0) 1)) (string->number (vector-ref (vector-ref m 0) 0))))])
          (relay "hold(null)")
          (relay "send(0)")
          (test-runner:wait-until (lambda () (not (equal? (list near single) (points)))))
          (settle!)
          (check-equal? '("short" "ok") (map (lambda (a) (field a "state")) (answers-since from)))
          (check-equal? '(4 10) (list (rows first) (rows second)))
          (let ([landed (points)])
            (check (> (document:line doc (cadr landed)) 306))
            (test-browser:press! page "x")
            (settle!)
            (check-equal? (+ (string-length text) 2) (string-length (text-now)))
            (test-browser:press! page "C-/")
            (settle!)
            (check-equal? (list text landed) (list (text-now) (points)))))))
    (for-each (lambda (value) (buffers:remove-span! (buffers:layer b hidden) value)) spans)
    (test-browser:wait-for-applied page)
    (settle!)))

(test "a way that meets the content's real end stops on the last row while a far one goes on; the command raises that the buffer ends only where the primary stayed"
  (let ([last (- (document:length doc) 1)])
    (cursors! far last)
    (let ([from (posts)])
      (test-browser:press! page "<down>")
      (settle!)
      (check-equal? '("end") (map (lambda (a) (field a "state")) (answers-since from)))
      (check-equal? last (cadr (points)))
      (check (not (= far (car (points))))))
    (cursors! last far)
    (check-equal? '((editing:next-line "end of buffer"))
      (failure (lambda () (test-browser:press! page "<down>") (settle!))))
    (check-equal? last (car (points)))
    (check (not (= far (cadr (points)))))))

(test "a way through a row that holds a view cannot be read beside the view's own rows: the move fails by saying so and no cursor moves"
  (let ([inner (views:make (buffers:make (buffers:free-name "inner") (views-test/prose:text 5)))] [at (line-start 303)])
    (buffers:insert! b at (views:view (list (cons 'view (views:id inner)) (cons 'buffer (buffers:name (views:buffer inner))))))
    (cursors! near (line-start 302))
    (check-equal? '((editing:next-line "its page cannot tell this view's layout"))
      (failure (lambda () (test-browser:press! page "C-u 3 C-n"))))
    (check-equal? (list near (line-start 302)) (points))
    (buffers:replace! b at (+ at 1) "")
    (test-browser:wait-for-applied page)
    (settle!)))

(test "the page reported no error"
  (check-equal? '#() (evaluate "window.__errors")))
