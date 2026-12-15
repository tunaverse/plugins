(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (web) (views) (layout) (buffers) (document)
        (editing) (undo) (echo-area) (options) (web-test relay) (views-test settled) (views-test box) (views-test reader)
        (views-test prose))

(define early
  (string-append web-test/relay:script
    ";(() => { window.__errors = []; window.addEventListener('error', (e) => window.__errors.push(String(e.message))); })();"
    views-test/reader:script))

(define page (test-browser:open (page-options [width 1000] [height 600]) early))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define b (buffers:make (buffers:free-name "prose") (views-test/prose:text 400)))

(layout:switch-to-buffer b)

;; Three views of the one buffer side by side, the first two half as
;; wide as the third: commands act on the first.
(define v (layout:selected-view))
(test-browser:press! page "C-x 3")
(test-browser:press! page "C-x 3")
(layout:select! v)

(define id (views:id v))

(define (settle!) (for-each (lambda (view) (views-test/settled:settle! page (views:id view))) (layout:views)))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (now) (buffers:document b))

(define (text) (document:text (now)))

(define (line-start n) (document:line-start (now) n))

(define (cursor) (car (views:cursors v)))

(define (place) (list (views:point v) (views:cursor-side (cursor))))

(define (relay js) (evaluate (string-append "window.__relay." js)))

(define (held) (vector->list (relay "bodies()")))

(define (wait-held n) (test-runner:wait-until (lambda () (= n (length (held)))) held))

(define (posts) (evaluate "window.__relay.log.length"))

;; What the page has posted since FROM, in the order made: a key, an
;; answer to a question, or something else.
(define (posted from)
  (map (lambda (body)
         (let ([post (string->json body)])
           (cond
             [(field post "event") => (lambda (e) (if (equal? (field e "type") "key") 'key 'event))]
             [(field post "report") => (lambda (r) (if (field r "q") (string->symbol (field r "state")) 'report))]
             [else 'applied])))
       (vector->list (evaluate (format "window.__relay.log.slice(~a)" from)))))

(define (key! key code . held)
  (evaluate
    (format "document.body.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: '~a', code: '~a'~a }))"
      key code (apply string-append (map (lambda (m) (format ", ~aKey: true" m)) held)))))

(define (read-move view pos side goal rows)
  (let ([r (evaluate (views-test/reader:call "move" (views:id view) (views-test/reader:plain b) pos side (or goal 'null) rows))])
    (and (pair? r) (list (field r "pos") (field r "side")))))

(define (go! pos)
  (relay "hold(null)")
  (views:set-point! v pos)
  (test-browser:wait-for-applied page)
  (settle!))

(define (frames!)
  (evaluate "new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(() => done(true))))"))

(define (style! id css)
  (evaluate (format "(() => { const s = document.createElement('style'); s.id = '~a'; s.textContent = '~a'; document.head.append(s); return true; })()" id css)))

(define (unstyle! id)
  (evaluate (format "document.getElementById('~a').remove() || true" id))
  (frames!)
  (settle!))

(define (failure thunk)
  (map (lambda (r) (list (condition-who r) (condition-message r))) (test-runner:reports-during thunk 1)))

(settle!)

(define (width view) (evaluate (format "document.getElementById('view-~a').getBoundingClientRect().width" (views:id view))))

(define wide (car (list-sort (lambda (a b) (> (width a) (width b))) (layout:views))))

(define start (+ (line-start 2) 12))

(test "W, Down, Down and X typed before any screen has come back land as the same keys typed one at a time, by the rows of the narrow view they were typed in, which are not the wide view's"
  (go! start)
  (check (> (width wide) (* 1.5 (width v))))
  (check (not (equal? (read-move v (+ start 1) 1 #f 2) (read-move wide (+ start 1) 1 #f 2))))
  (let ([before (text)])
    (for-each (lambda (key) (test-browser:press! page key) (settle!)) '("w" "<down>" "<down>" "x"))
    (let ([serial (list (text) (place))])
      (check (not (equal? before (car serial))))
      (test-browser:press! page "C-/ C-/")
      (settle!)
      (check-equal? before (text))
      (go! start)
      (let ([from (posts)])
        (relay "holdStream()")
        (key! "w" "KeyW")
        (key! "ArrowDown" "ArrowDown")
        (key! "ArrowDown" "ArrowDown")
        (key! "x" "KeyX")
        (test-runner:wait-until (lambda () (= 4 (length (filter (lambda (p) (eq? p 'key)) (posted from))))))
        (check-equal? '(key key key key) (filter (lambda (p) (memq p '(key ok short end unsupported))) (posted from)))
        (relay "sendStream()")
        (test-runner:wait-until (lambda () (equal? (car serial) (text))))
        (settle!)
        (check-equal? serial (list (text) (place)))
        (check-equal? '(key key key key ok ok) (filter (lambda (p) (memq p '(key ok short end unsupported))) (posted from))))
      (test-browser:press! page "C-/ C-/")
      (settle!)
      (check-equal? before (text)))))

(test "a jump to the buffer's end and Up, typed before the jump's screen has come back, land on the row above the last"
  (go! start)
  (relay "holdStream()")
  (key! ">" "Period" "alt" "shift")
  (key! "ArrowUp" "ArrowUp")
  (test-runner:wait-for-batch)
  (relay "sendStream()")
  (test-runner:wait-until (lambda () (> (views:point v) (line-start 390))))
  (settle!)
  (let ([last (- (document:length (now)) 1)])
    (check-equal? (read-move v last 1 #f -1) (place))
    (check (< (views:point v) last))))

;; A place set on the element by hand names a row the page is not drawn,
;; as a server's does while the rows it asked for are on their way: the
;; element has not laid its newest place when it reads the move. The
;; server takes the answer for one nobody asked, which it counts.
(test "a move is answered from the rows it needs, though the view's newest place is not yet laid"
  (go! start)
  (let ([from (posts)] [ignored (web:ignored-answers)] [want (read-move v start 1 #f 1)])
    (evaluate (format (string-append "(() => { const view = document.getElementById('view-~a');"
                                     " view.setAttribute('place', JSON.stringify({ n: 987654321, to: [399, 0], at: 'start', off: 0 }));"
                                     " view.setAttribute('question', JSON.stringify({ q: 987654322, kind: 'move', rows: 1, cursors: [[~a, 1, null]] }));"
                                     " return true; })()")
                      id start))
    (test-runner:wait-until (lambda () (= (+ ignored 1) (web:ignored-answers))))
    (let ([answer (car (filter (lambda (r) (eqv? 987654322 (field r "q")))
                               (map (lambda (body) (or (field (string->json body) "report") '()))
                                    (vector->list (evaluate (format "window.__relay.log.slice(~a)" from))))))])
      (check-equal? "ok" (field answer "state"))
      (check (not (eqv? 987654321 (field answer "placed"))))
      (check-equal? want (let ([to (vector-ref (field (field answer "result") "to") 0)]) (list (vector-ref to 0) (vector-ref to 1)))))))

(test "a font that changes after the page has read the rows leaves the move where it was read; the next move reads the rows as they are"
  (go! (+ (line-start 9) 40))
  (let* ([from (place)] [read (read-move v (car from) 1 #f 1)])
    (relay "hold('\"q\":')")
    (test-browser:press! page "<down>")
    (wait-held 1)
    (style! "spaced" ".view { letter-spacing: 1.5px; }")
    (frames!)
    (let ([after (read-move v (car from) 1 #f 1)])
      (check (not (equal? read after)))
      (relay "hold(null)")
      (relay "send(0)")
      (test-runner:wait-until (lambda () (not (equal? from (place)))))
      (settle!)
      (check-equal? read (place))
      (go! (car from))
      (let ([spaced (read-move v (car from) 1 #f 1)])
        (test-browser:press! page "<down>")
        (settle!)
        (check-equal? spaced (place))))
    (unstyle! "spaced")))

;; A change made in the task that sends the keys: no observer of the
;; view has run when the rows are read.
(define (change-and-move! css)
  (evaluate (format (string-append "(() => { const s = document.createElement('style'); s.id = 'changed'; s.textContent = '~a'; document.head.append(s);"
                                   " document.body.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: 'ArrowDown', code: 'ArrowDown' }));"
                                   " document.body.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: 'ArrowDown', code: 'ArrowDown' })); return true; })()")
                    css)))

(define (moved-as-changed! at css)
  (go! at)
  (let* ([from (place)] [old (read-move v at 1 #f 2)] [cells (call-with-values (lambda () (views:body-size v (test-browser:client page))) list)])
    (change-and-move! css)
    (test-runner:wait-until (lambda () (not (equal? from (place)))))
    (settle!)
    (let ([landed (place)])
      (go! at)
      (let ([new (read-move v at 1 #f 2)])
        (unstyle! "changed")
        (list (equal? old new) (equal? new landed) (equal? cells (call-with-values (lambda () (views:body-size v (test-browser:client page))) list)))))))

(test "a font that changes in the task of the keys is read as changed"
  (check-equal? '(#f #t #t) (moved-as-changed! (+ (line-start 9) 40) ".view { word-spacing: 2px; }")))

;; In a font whose characters differ in width a row breaks by the
;; pixel, so a view narrower by less than a cell breaks some row
;; elsewhere: the first of these positions two rows down from which it
;; does.
(test "a view narrower by less than one of its cells, changed in the task of the keys, is read at its width, though it tells of no other size"
  (style! "proportional" ".view { font-family: sans-serif; }")
  (frames!)
  (settle!)
  (let* ([spare (evaluate (format (string-append "(() => { const view = document.getElementById('view-~a'); const s = scrollBox(view); const c = getComputedStyle(s);"
                                                 " const ch = parseFloat(getComputedStyle(view.shadowRoot.getElementById('cell')).inlineSize);"
                                                 " return (s.clientWidth - parseFloat(c.paddingLeft) - parseFloat(c.paddingRight)) % ch; })()")
                                  id))]
         [css (format "#view-~a { padding-inline-end: ~apx !important; }" id (/ (round (* spare 60)) 100.0))]
         [candidates (map (lambda (line) (+ (line-start line) 40)) '(2 4 6 7 9 11 13 14))]
         [landings (lambda () (map (lambda (at) (read-move v at 1 #f 2)) candidates))]
         [wide (landings)]
         [narrow (begin (style! "changed" css) (frames!) (settle!) (landings))])
    (unstyle! "changed")
    (check (> spare 1))
    (let ([at (exists (lambda (at a b) (and (not (equal? a b)) at)) candidates wide narrow)])
      (check at)
      (when at
        (check-equal? '(#f #t #t) (moved-as-changed! at css)))))
  (unstyle! "proportional"))

(test "an edit another page makes while the page's answer is on its way has the rows read again, and the move lands by the text as the edit left it"
  (go! (+ (line-start 9) 40))
  (let ([from (posts)] [before (text)])
    (relay "hold('\"q\":')")
    (test-browser:press! page "<down>")
    (wait-held 1)
    (buffers:replace! b (line-start 8) (line-start 8) "some words put in above the cursor by another hand ")
    (test-browser:wait-for-applied page)
    (frames!)
    (let* ([moved (place)] [want (read-move v (car moved) 1 #f 1)])
      (relay "hold(null)")
      (relay "send(0)")
      (test-runner:wait-until (lambda () (not (equal? moved (place)))))
      (settle!)
      (check-equal? want (place))
      (check-equal? '(key ok ok) (filter (lambda (p) (memq p '(key ok short end unsupported))) (posted from))))
    (buffers:replace! b (line-start 8) (+ (line-start 8) 51) "")
    (check-equal? before (text))))

(define (caret-x)
  (rectangle-x (test-browser:call (lambda () (views-test/box:caret page id)))))

(test "a stylesheet that changes the view's font, with no screen and no size of the view changed, moves the caret to where its position now lies"
  (go! (+ (line-start 2) 30))
  (let ([before (caret-x)] [screens (evaluate "Number(document.querySelector('main#screen').dataset.count)")])
    (style! "spaced" ".view { letter-spacing: 1.5px; }")
    (frames!)
    (let ([want (evaluate (views-test/reader:call "caret" id (views-test/reader:plain b) (views:point v) 1))])
      (check (> (abs (- (field want "x") before)) 5))
      (check (< (abs (- (field want "x") (caret-x))) 1))
      (check-equal? screens (evaluate "Number(document.querySelector('main#screen').dataset.count)")))
    (unstyle! "spaced")))

(test "a view the page lays out as nothing cannot tell its rows: the move fails by saying so and nothing moves"
  (go! (+ (line-start 2) 30))
  (let ([from (place)])
    (style! "gone" (format "#view-~a { display: none !important; }" id))
    (frames!)
    (check-equal? '((editing:next-line "its page cannot tell this view's layout"))
      (failure (lambda () (test-browser:press! page "<down>"))))
    (check-equal? from (place))
    (unstyle! "gone")))

(test "the page reported no error"
  (check-equal? '#() (evaluate "window.__errors")))
