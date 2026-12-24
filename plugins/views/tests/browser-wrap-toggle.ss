#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (document) (editing) (options)
        (commands) (keys) (web-test relay) (views-test settled) (views-test box) (views-test reader) (views-test carets)
        (views-test prose) (views-test one-line))

(define page
  (test-browser:open (page-options [width 1000] [height 700]) (string-append web-test/relay:script ";" views-test/reader:script)))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(options:set! views:hand-scroll-moves-point #f)

(define v (layout:selected-view))

(define (id) (views:id v))

(define (settle!)
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (id)))

(define (source) (views-test/reader:plain (views:buffer v)))

(define (view-js js) (evaluate (format "(() => { const view = document.getElementById('view-~a'); return ~a; })()" (id) js)))

(define (offsets) (view-js "[scrollBox(view).scrollLeft, scrollBox(view).scrollTop]"))

;; The first position that shows in the view, at its top left corner,
;; and how many positions lie between it and the last that shows.
(define (shown)
  (let ([s (evaluate (views-test/reader:call "shown" (id) (source)))])
    (and (vector? s) (cons (vector-ref s 0) (- (vector-ref s 1) (vector-ref s 0))))))

(define (corner) (car (shown)))

(define (cursor-in-view?)
  (view-js (string-append
             "(() => { const c = caretOf(view); if (c === null) return false;"
             " const a = view.getBoundingClientRect(); const r = c.getBoundingClientRect();"
             " return r.top >= a.top - 0.5 && r.bottom <= a.bottom + 0.5 && r.left >= a.left - 0.5 && r.right <= a.right + 0.5; })()")))

(define (untrue) (views-test/carets:untrue page v (source)))

(define (wrapping?) (buffers:with-buffer (views:buffer v) (views:wrap-lines)))

;; Wrapping turned on or off, as a command that sets the option for the
;; buffer does. The value is shown where the view was hidden in no frame
;; until the page came to rest and the page has carried out the place it
;; was drawn, so that no place waits for rows the page may come to hold
;; later; else it is the count of frames and whether the place was laid.
(define (switch!)
  (view-js (string-append
             "(() => { window.__hidden = 0; const c = () => view.shadowRoot.getElementById('content');"
             " const look = () => { if (c().style.opacity === '0') window.__hidden += 1; if (window.__looking) requestAnimationFrame(look); };"
             " window.__looking = true; requestAnimationFrame(look); return true; })()"))
  (buffers:with-buffer (views:buffer v) (options:set-local! views:wrap-lines (not (views:wrap-lines))))
  (settle!)
  (let ([hidden (evaluate "(window.__looking = false, window.__hidden)")]
        [laid? (view-js (string-append
                          "(() => { const told = window.__relay.log.map((body) => JSON.parse(body).report)"
                          ".filter((r) => r && r.type === 'view' && r.id === Number(view.dataset.view));"
                          " return told.length > 0 && told[told.length - 1].placed === JSON.parse(view.getAttribute('place')).n; })()"))])
    (if (and (eqv? hidden 0) laid?) 'shown (list hidden laid?))))

;; A wheel's scroll, waited for until the view has come to rest where
;; it took it: the rest makes the view's place, which the page is then
;; drawn under a new number.
(define (wheel! dx dy)
  (let* ([selector (format "#view-~a" (id))]
         [box (test-browser:call (lambda () (element-box (car (page-query page selector)))))]
         [place (lambda () (view-js "JSON.parse(view.getAttribute('place')).n"))]
         [before (place)])
    (test-browser:call
      (lambda () (page-wheel! page (make-point (+ (rectangle-x box) 200) (+ (rectangle-y box) 100)) dx dy)))
    (let loop ([passes 0])
      (settle!)
      (when (eqv? before (place))
        (when (= passes 100)
          (assertion-violation 'wheel! "the view did not come to rest"))
        (loop (+ passes 1))))))

(define (show! b wrap?)
  (buffers:with-buffer b (options:set-local! views:wrap-lines wrap?))
  (layout:switch-to-buffer b)
  (settle!))

(define target 1)

;; The cursor is moved by a key of the page's, as a user's command moves
;; it, so that the page leads the view.
(commands:define-command (go-to-target)
  "Moves point to the position the test chose."
  (views:set-point! (views:current) target))

(keys:bind! keys:global "C-c g" go-to-target)

(define (go! position)
  (set! target position)
  (test-browser:press! page "C-c g")
  (settle!))

(define long (buffers:make (buffers:free-name "one line") (string-append (views-test/one-line:text 750000) "\n")))

;; A switch keeps what stood at the view's corner there to within two
;; rows of text. A place in a piece of a long line is kept as a share
;; of the piece, whose rows are not all as long; and where a wrapped
;; line's rows break depends on which of its pieces the page holds,
;; which a switch changes.
(define (near? a b columns) (<= (abs (- a b)) (* 2 columns)))

(test "in a wrapped line of 750,000 characters, after C-v three times, turning wrapping off keeps the cursor in view with its caret where it stands and hides the view in no frame; a character typed then moves the view no further than itself; and turning wrapping on again keeps the cursor in view"
  (show! long #t)
  (go! 1)
  (test-browser:press! page "C-v C-v C-v")
  (settle!)
  (let ([point (views:point v)])
    (check (> point 5000))
    (check-equal? '(#t ()) (list (cursor-in-view?) (untrue)))
    (check-equal? '(shown #f #t () 0) (list (switch!) (wrapping?) (cursor-in-view?) (untrue) (vector-ref (offsets) 1)))
    (let ([before (offsets)])
      (test-browser:type! page "x")
      (settle!)
      (check-equal? (list (+ point 1) #t) (list (views:point v) (cursor-in-view?)))
      (check (< (abs (- (vector-ref (offsets) 0) (vector-ref before 0))) 20))
      (check-equal? (vector-ref before 1) (vector-ref (offsets) 1)))
    (test-browser:press! page "DEL")
    (settle!)
    (check-equal? '(shown #t #t () 0) (list (switch!) (wrapping?) (cursor-in-view?) (untrue) (vector-ref (offsets) 0)))))

(test "a cursor on the bottom row of what a wrapped line of 750,000 characters shows, pieces past the one at the top, that a hand's scroll left in view is in view when wrapping goes off"
  (show! long #t)
  (go! 1)
  (test-browser:press! page "C-v C-v")
  (settle!)
  (let ([s (shown)])
    (go! (+ (car s) (cdr s) -200))
    (wheel! 0 40)
    (check (> (- (views:point v) (corner)) 2560))
    (check-equal? '(#t #f) (list (cursor-in-view?) (views:following? v)))
    (check-equal? '(shown #f #t ()) (list (switch!) (wrapping?) (cursor-in-view?) (untrue)))))

;; Wrapping switched, with the cursor out of view: what the view's
;; corner showed stays there, and the view does not go to the cursor.
;; The characters a row holds are those the view shows of the line
;; while it does not wrap.
(define (kept-corner)
  (let ([before (shown)])
    (check-equal? '(#f #f) (list (cursor-in-view?) (views:following? v)))
    (let* ([switched (switch!)] [after (shown)])
      (list switched (cursor-in-view?) (untrue) (near? (car after) (car before) (+ 1 (min (cdr before) (cdr after))))))))

(test "with the cursor above what a wrapped line of 750,000 characters shows, turning wrapping off leaves at the view's corner what stood there, and turning it on again does too; the view goes to the cursor neither time"
  (show! long #t)
  (go! 300)
  (wheel! 0 6000)
  (check (> (corner) 20000))
  (check-equal? '(shown #f () #t) (kept-corner))
  (check-equal? '(shown #f () #t) (kept-corner)))

(test "six switches of wrapping, with the cursor out of view in a line of 750,000 characters, do not let the place creep: the view's corner shows the same text each time wrapping is off and the same each time it is on, each within two rows of what stood there before the first"
  (show! long #t)
  (go! 300)
  (wheel! 0 9000)
  (let ([origin (corner)])
    (let loop ([k 0] [corners '()] [columns #f])
      (if (< k 6)
          (begin
            (check-equal? '(shown #f) (list (switch!) (cursor-in-view?)))
            (let ([s (shown)])
              (loop (+ k 1) (cons (car s) corners) (if (wrapping?) columns (+ 1 (cdr s))))))
          (let ([corners (reverse corners)])
            (check-equal? (list (car corners) (cadr corners) (car corners) (cadr corners) (car corners) (cadr corners)) corners)
            (check (for-all (lambda (c) (near? c origin columns)) corners)))))))

(test "with the cursor below what a wrapped line of 750,000 characters shows, turning wrapping off leaves at the view's corner what stood there, and turning it on again does too; the view goes to the cursor neither time"
  (show! long #t)
  (go! 60000)
  (wheel! 0 -3000)
  (check (< 20000 (corner) (+ (corner) (cdr (shown))) 60000))
  (check-equal? '(shown #f () #t) (kept-corner))
  (check-equal? '(shown #f () #t) (kept-corner)))

(test "where a hand has scrolled a line of 750,000 characters sideways, turning wrapping on lays at the top of the view the text that stood at its left edge"
  (show! long #f)
  (go! 1)
  (wheel! 30000 0)
  (check (> (corner) 3000))
  (check-equal? '(shown #f () #t) (kept-corner))
  (check-equal? '(#t 0) (list (wrapping?) (vector-ref (offsets) 0))))

(define (doc-of) (buffers:document (views:buffer v)))

(test "where a hand has scrolled sideways past the end of every short line, in lines of which one lower in the view is 20,000 characters long, turning wrapping on lays at the top of the view the text of that line that stood at the left edge"
  (let ([b (buffers:make (buffers:free-name "mixed")
             (string-append (apply string-append (map (lambda (i) (format "short line ~a\n" i)) (iota 6)))
                            (views-test/one-line:text 20000) "\n"
                            (apply string-append (map (lambda (i) (format "last line ~a\n" i)) (iota 6)))))])
    (show! b #f)
    (go! 1)
    (wheel! 30000 0)
    (check (< (document:line-start (doc-of) 7) (corner) (document:line-start (doc-of) 8)))
    (check-equal? '(shown #f () #t) (kept-corner))
    (check-equal? '(#t 0) (list (wrapping?) (vector-ref (offsets) 0)))))

(test "a cursor a hand's scroll left in view, below a line of 100,000 characters that does not wrap, is in view when wrapping goes on and puts that line's hundreds of rows between the view's top and the cursor"
  (let ([b (buffers:make (buffers:free-name "between")
             (string-append (apply string-append (map (lambda (i) (format "short line ~a\n" i)) (iota 8)))
                            (views-test/one-line:text 100000) "\n"
                            (apply string-append (map (lambda (i) (format "last line ~a\n" i)) (iota 60)))))])
    (show! b #f)
    (go! (+ (document:line-start (doc-of) 25) 3))
    (wheel! 0 20)
    (check-equal? '(2 #t #f) (list (document:line (doc-of) (corner)) (cursor-in-view?) (views:following? v)))
    (check-equal? '(shown #t #t ()) (list (switch!) (wrapping?) (cursor-in-view?) (untrue)))
    (check (> (document:line (doc-of) (corner)) 8))))

(test "a line of 200,000 characters that ends its buffer, with the cursor twenty pieces along and in view where a hand left it: turning wrapping on keeps the cursor in view"
  (let ([b (buffers:make (buffers:free-name "no newline") (views-test/one-line:text 200000))])
    (show! b #f)
    (go! 10300)
    (wheel! 40 0)
    (check-equal? '(#t #f) (list (cursor-in-view?) (views:following? v)))
    (let ([before (shown)])
      (check-equal? '(shown #t #t ()) (list (switch!) (wrapping?) (cursor-in-view?) (untrue)))
      (check (near? (corner) (car before) (+ 1 (cdr before)))))
    (check-equal? '(shown #f #t ()) (list (switch!) (wrapping?) (cursor-in-view?) (untrue)))))

(test "at the end of a buffer of one line of 750,000 characters, turning wrapping off and on again keeps the buffer's end and the cursor in view"
  (show! long #t)
  (test-browser:press! page "M->")
  (settle!)
  (let ([end (- (document:length (doc-of)) 1)])
    (check-equal? (list end #t) (list (views:point v) (cursor-in-view?)))
    (check-equal? '(shown #f #t ()) (list (switch!) (wrapping?) (cursor-in-view?) (untrue)))
    (check-equal? '(shown #t #t ()) (list (switch!) (wrapping?) (cursor-in-view?) (untrue)))
    (check-equal? end (views:point v))))

(define prose (buffers:make (buffers:free-name "prose") (views-test/prose:text 400)))

(define (line-start n) (document:line-start (doc-of) n))

(test "in ordinary lines, with the cursor above the view and the view's top edge inside a line that wraps, turning wrapping off lays that line at the top from its start with no offset across, and turning it on again keeps it there; the view goes to the cursor neither time"
  (show! prose #t)
  (go! (+ (line-start 2) 3))
  (wheel! 0 1250)
  (let* ([before (corner)] [line (document:line (doc-of) before)])
    (check (> before (line-start line)))
    (check-equal? '(#f #f) (list (cursor-in-view?) (views:following? v)))
    (check-equal? (list 'shown #f #f '() (line-start line) 0)
      (list (switch!) (wrapping?) (cursor-in-view?) (untrue) (corner) (vector-ref (offsets) 0)))
    (check-equal? (list 'shown #t #f '() (line-start line) 0)
      (list (switch!) (wrapping?) (cursor-in-view?) (untrue) (corner) (vector-ref (offsets) 0)))))

(test "in ordinary lines, a cursor a hand's scroll left in view, on a row of its line that is not the first, is in view when wrapping goes off, though the view must go sideways for it, and when wrapping goes on again"
  (show! prose #t)
  (let ([long (find (lambda (n) (> (- (line-start (+ n 1)) (line-start n)) 280)) (map (lambda (i) (+ i 40)) (iota 100)))])
    (go! (+ (line-start long) 240)))
  (wheel! 0 40)
  (check-equal? '(#t #f) (list (cursor-in-view?) (views:following? v)))
  (check-equal? '(shown #f #t ()) (list (switch!) (wrapping?) (cursor-in-view?) (untrue)))
  (check (> (vector-ref (offsets) 0) 0))
  (check-equal? '(shown #t #t () 0) (list (switch!) (wrapping?) (cursor-in-view?) (untrue) (vector-ref (offsets) 0))))

(test "in ordinary lines that do not wrap, a cursor a hand's scroll left in view near the bottom is in view when wrapping goes on, though its row is then more rows below the view's top than a page is first drawn"
  (show! prose #f)
  (go! (+ (line-start 60) 2))
  (wheel! 0 40)
  (let ([below (+ (document:line (doc-of) (corner)) 34)])
    (go! (+ (line-start below) 2))
    (wheel! 0 20)
    (check-equal? '(#t #f) (list (cursor-in-view?) (views:following? v)))
    (check-equal? '(shown #t #t ()) (list (switch!) (wrapping?) (cursor-in-view?) (untrue)))
    (check-equal? (+ (line-start below) 2) (views:point v))))

(test "at the end of a buffer of ordinary lines, turning wrapping off and on again keeps the buffer's end and the cursor in view"
  (show! prose #t)
  (test-browser:press! page "M->")
  (settle!)
  (check-equal? '(shown #f #t ()) (list (switch!) (wrapping?) (cursor-in-view?) (untrue)))
  (check-equal? '(shown #t #t ()) (list (switch!) (wrapping?) (cursor-in-view?) (untrue))))
