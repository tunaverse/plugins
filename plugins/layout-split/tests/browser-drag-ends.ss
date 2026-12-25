#!tuna
(import (tuna) (test) (test-runner) (test-browser) (test-user) (cdp) (cdp page) (design-tokens) (web) (layout) (layout-split) (views) (buffers)
        (document) (editing) (layout-split-test parts) (web-test relay))

(define atom layout-split-test/parts:atom)
(define named layout-split-test/parts:named)
(define set-parts! layout-split-test/parts:set-parts!)
(define attributes-of layout-split-test/parts:attributes-of)

(define page (test-browser:open (page-options [width 1200] [height 800] [color-scheme (color-scheme light)]) web-test/relay:script))

(define (fresh name) (views:make (named name)))

(define (row . parts) (apply layout-split:container '((direction . row)) parts))

(define (show! parts)
  (set-parts! parts)
  (layout:select! (car (layout:views)))
  (test-browser:wait-for-applied page))

(define (query p selector) (test-browser:call (lambda () (page-query p selector))))

(define (box e) (test-browser:call (lambda () (element-box e))))

(define (start-of v) (document:node-start (if (views:view? v) (layout:view-node v) v)))

(define (divider-before p v) (car (query p (format ".split-divider[data-at=\"~a\"]" (start-of v)))))

(define (part-element p v) (car (query p (format ".split-child:has(> :not(.split-divider)[data-at=\"~a\"])" (start-of v)))))

(define (width p v) (rectangle-width (box (part-element p v))))

(define (centre e)
  (let ([r (box e)]) (make-point (+ (rectangle-x r) (/ (rectangle-width r) 2)) (+ (rectangle-y r) (/ (rectangle-height r) 2)))))

(define (moved at dx dy) (make-point (+ (point-x at) dx) (+ (point-y at) dy)))

(define (near? a b) (< (abs (- a b)) 1))

(define (weight-of v) (let ([w (assq 'weight (attributes-of v))]) (if w (cdr w) 1)))

(define (text-of v) (document:text (buffers:document (views:buffer v))))

(define (evaluate p js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session p) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(define (relay js) (evaluate page (string-append "window.__relay." js)))

(define (held) (vector->list (relay "bodies()")))

(define (wait-held n) (test-runner:wait-until (lambda () (= n (length (held)))) held))

(define answers "hold('\"q\":')")

(define (posts) (relay "log.length"))

;; The posts since FROM that the expression, of a post's parsed body b,
;; keeps.
(define (posts-since from keep)
  (relay (format "log.slice(~a).map((body) => JSON.parse(body)).filter((b) => ~a).length" from keep)))

(define drag-answers "b.report && b.report.type === 'drag'")

(define (answers-since from what)
  (posts-since from (string-append drag-answers " && " what)))

;; The mouse as a hand moves it, with no wait for what Tuna makes of it:
;; test-browser's own presses return once the page has applied the next
;; screen, which a test that holds the stream or a post keeps from it.
(define (mouse! type at buttons)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchMouseEvent"
        (list (cons "type" type) (cons "x" (inexact (point-x at))) (cons "y" (inexact (point-y at)))
              (cons "button" (if (and (fx= buttons 0) (string=? type "mouseMoved")) "none" "left"))
              (cons "buttons" buttons) (cons "clickCount" (if (string=? type "mouseMoved") 0 1)))))))

(define (press-at! at)
  (mouse! "mouseMoved" at 0)
  (mouse! "mousePressed" at 1))

(define (drag-to! at) (mouse! "mouseMoved" at 1))

(define (release-at! at) (mouse! "mouseReleased" at 0))

(define (drawn-drags p) (length (query p "tuna-split[drag]")))

(define (px-written?)
  (evaluate page "[...document.querySelectorAll('.split-child')].some((e) => (e.getAttribute('style') ?? '').includes('px'))"))

(define (settle!)
  (test-runner:wait-for-batch)
  (test-browser:wait-for-applied page))

(test "between a divider's press and its release the page posts no pointer move, and writes no length on a part"
  (let ([a (fresh "a")] [b (fresh "b")])
    (show! (row (atom a) (atom b)))
    (let* ([divider (divider-before page b)] [at (centre divider)] [before (width page a)] [from (posts)])
      (test-browser:press-button! page divider)
      (test-browser:move-pointer! page (moved at 40 0))
      (test-browser:move-pointer! page (moved at 80 0))
      (test-runner:wait-until (lambda () (near? (+ before 80) (width page a))))
      (check-equal? #f (px-written?))
      (check-equal? 1 (drawn-drags page))
      (test-browser:release-button! page)
      (check-equal? 0 (posts-since from "b.event && b.event.type === 'pointer' && b.event.action === 'move'"))
      (check-equal? 1 (answers-since from "b.report.changes.length === 2"))
      (check-equal? (list #f 0) (list (px-written?) (drawn-drags page)))
      (check-compare near? (+ before 80) (width page a))
      (check (> (weight-of a) 1)))))

(test "a click on a divider, released before the screen that draws its question, is answered at once with no lengths, and the next key runs"
  (let ([a (views:make (buffers:make (buffers:free-name "clicked") "one"))] [b (fresh "b")])
    (show! (row (atom a) (atom b)))
    (let ([at (centre (divider-before page b))] [from (posts)])
      (relay "holdStream()")
      (press-at! at)
      (release-at! at)
      (test-runner:wait-until (lambda () (= 1 (posts-since from "b.event && b.event.action === 'up'"))))
      (check-equal? 0 (answers-since from "true"))
      (relay "sendStream()")
      (test-runner:wait-until (lambda () (= 1 (answers-since from "true"))))
      (check-equal? 1 (answers-since from "b.report.changes.length === 0"))
      (settle!)
      (test-browser:press! page "x")
      (check-equal? "xone" (text-of a))
      (check-equal? '(() ()) (map attributes-of (list a b))))))

(test "a drag made and released before the screen that draws its question stores the lengths it reached"
  (let ([a (fresh "a")] [b (fresh "b")])
    (show! (row (atom a) (atom b)))
    (let ([at (centre (divider-before page b))] [before (width page a)] [from (posts)])
      (relay "holdStream()")
      (press-at! at)
      (drag-to! (moved at 30 0))
      (drag-to! (moved at 60 0))
      (release-at! (moved at 60 0))
      (test-runner:wait-until (lambda () (= 1 (posts-since from "b.event && b.event.action === 'up'"))))
      (check-compare near? before (width page a))
      (relay "sendStream()")
      (test-runner:wait-until (lambda () (> (weight-of a) 1)))
      (settle!)
      (check-compare near? (+ before 60) (width page a))
      (check-equal? 1 (answers-since from "true")))))

(test "of two presses made before the first's question is drawn, the question follows the newer and one length is stored; the second press, on a split since replaced, is refused as stale"
  (let ([a (fresh "a")] [b (fresh "b")])
    (show! (row (atom a) (atom b)))
    (let ([at (centre (divider-before page b))] [before (width page a)] [from (posts)] [version (buffers:version layout:buffer)])
      (check-equal? '("Stale click: what was clicked is gone")
        (map condition-message
             (test-runner:reports-during
               (lambda ()
                 (relay "holdStream()")
                 (press-at! at)
                 (drag-to! (moved at 60 0))
                 (release-at! (moved at 60 0))
                 (press-at! at)
                 (drag-to! (moved at 30 0))
                 (test-runner:wait-until (lambda () (= 2 (posts-since from "b.event && b.event.action === 'down'"))))
                 (relay "sendStream()")
                 (test-runner:wait-until (lambda () (near? (+ before 30) (width page a))))
                 (release-at! (moved at 30 0)))
               1)))
      (settle!)
      (check-equal? (list 1 1) (list (answers-since from "true") (answers-since from "b.report.changes !== null")))
      (check-equal? 1 (length (buffers:edits-since layout:buffer version)))
      (check-compare near? (+ before 30) (width page a)))))

(test "of two clicks made before the first's question is drawn, each question is answered once: the first with no lengths, the second, about a press already asked about, with no drag"
  (let ([a (fresh "a")] [b (fresh "b")])
    (show! (row (atom a) (atom b)))
    (let ([at (centre (divider-before page b))] [from (posts)])
      (relay "holdStream()")
      (press-at! at)
      (release-at! at)
      (press-at! (moved at 1 0))
      (release-at! (moved at 1 0))
      (test-runner:wait-until (lambda () (= 2 (posts-since from "b.event && b.event.action === 'up'"))))
      (relay "sendStream()")
      (test-runner:wait-until (lambda () (= 2 (answers-since from "true"))))
      (settle!)
      (check-equal? (list 1 1)
        (list (answers-since from "b.report.changes !== null && b.report.changes.length === 0") (answers-since from "b.report.changes === null")))
      (check-equal? '(() ()) (map attributes-of (list a b))))))

(test "after a button released outside the window ends a drag, a click on text moves point"
  (let ([a (views:make (buffers:make (buffers:free-name "pointed") "one two three\n"))] [b (fresh "b")])
    (show! (row (atom a) (atom b)))
    (let ([divider (divider-before page b)])
      (let ([at (centre divider)])
        (test-browser:press-button! page divider)
        (test-browser:move-pointer! page (moved at 40 0))
        (test-browser:release-outside! page (moved at 40 0)))
      (check (> (weight-of a) 1))
      (views:set-point! a 1)
      (test-browser:wait-for-applied page)
      (test-browser:click! page (car (query page (format "#view-~a .line" (views:id a)))))
      (check (> (views:point a) 1)))))

(test "a quit key during a drag with a key typed before it puts the lengths back, stores nothing, never runs the key, and says so"
  (let ([a (views:make (buffers:make (buffers:free-name "quit") "one"))] [b (fresh "b")])
    (show! (row (atom a) (atom b)))
    (let* ([divider (divider-before page b)] [at (centre divider)] [before (map (lambda (v) (width page v)) (list a b))])
      (test-browser:press-button! page divider)
      (test-browser:move-pointer! page (moved at 40 0))
      (test-browser:move-pointer! page (moved at 80 0))
      (test-runner:wait-until (lambda () (near? (+ (car before) 80) (width page a))))
      (test-browser:press! page "x")
      (check-equal? '((layout-split:mouse-drag-divider "a quit ended it, so 1 input typed after it was not run"))
        (map (lambda (r) (list (condition-who r) (condition-message r)))
             (test-runner:reports-during (lambda () (test-browser:press! page "C-g")) 1)))
      (test-runner:wait-until (lambda () (equal? before (map (lambda (v) (width page v)) (list a b)))))
      (test-browser:release-button! page)
      (check-equal? (list "one" '(() ())) (list (text-of a) (map attributes-of (list a b))))
      (check-equal? before (map (lambda (v) (width page v)) (list a b))))))

(test "an answer that reaches Tuna after the release's post is stored once, and the release runs once"
  (let ([a (fresh "a")] [b (fresh "b")])
    (show! (row (atom a) (atom b)))
    (let* ([divider (divider-before page b)] [at (centre divider)] [version (buffers:version layout:buffer)])
      (test-browser:press-button! page divider)
      (test-browser:move-pointer! page (moved at 40 0))
      (test-browser:move-pointer! page (moved at 80 0))
      (relay answers)
      (test-browser:release-button! page)
      (wait-held 1)
      (check-equal? '(() ()) (map attributes-of (list a b)))
      (relay "hold(null)")
      (relay "send(0)")
      (test-runner:wait-until (lambda () (> (weight-of a) 1)))
      (settle!)
      (check-equal? 1 (length (buffers:edits-since layout:buffer version))))))

(test "an answer whose post is lost is raised again, and stored once"
  (let ([a (fresh "a")] [b (fresh "b")])
    (show! (row (atom a) (atom b)))
    (let* ([divider (divider-before page b)] [at (centre divider)] [version (buffers:version layout:buffer)])
      (test-browser:press-button! page divider)
      (test-browser:move-pointer! page (moved at 40 0))
      (test-browser:move-pointer! page (moved at 80 0))
      (relay answers)
      (test-browser:release-button! page)
      (wait-held 1)
      (relay "drop(0)")
      (wait-held 1)
      (relay "hold(null)")
      (relay "send(0)")
      (test-runner:wait-until (lambda () (> (weight-of a) 1)))
      (settle!)
      (check-equal? 1 (length (buffers:edits-since layout:buffer version))))))

(test "an answer that arrives twice is stored once, and the copy is counted"
  (let ([a (fresh "a")] [b (fresh "b")])
    (show! (row (atom a) (atom b)))
    (let* ([divider (divider-before page b)] [at (centre divider)] [version (buffers:version layout:buffer)] [ignored (web:ignored-answers)])
      (test-browser:press-button! page divider)
      (test-browser:move-pointer! page (moved at 40 0))
      (test-browser:move-pointer! page (moved at 80 0))
      (relay answers)
      (test-browser:release-button! page)
      (wait-held 1)
      (let ([body (car (held))] [stored #f])
        (relay "hold(null)")
        (relay "send(0)")
        (test-runner:wait-until (lambda () (> (weight-of a) 1)))
        (settle!)
        (set! stored (map attributes-of (list a b)))
        (relay (format "repeat(~s)" body))
        (settle!)
        (check-equal? (+ ignored 1) (web:ignored-answers))
        (check-equal? stored (map attributes-of (list a b)))
        (check-equal? 1 (length (buffers:edits-since layout:buffer version)))))))

(test "while one page drags, another's key runs at once and its screens draw no question; when the dragging page goes, its command fails by name and nothing is stored"
  (let ([a (views:make (buffers:make (buffers:free-name "other") "one"))] [b (fresh "b")]
        [other (test-browser:open (page-options [width 1200] [height 800]))])
    (show! (row (atom a) (atom b)))
    (test-browser:wait-for-applied other)
    (let* ([divider (divider-before other b)] [at (centre divider)] [before (width page a)])
      (test-browser:press-button! other divider)
      (test-browser:move-pointer! other (moved at 40 0))
      (test-browser:move-pointer! other (moved at 80 0))
      (test-runner:wait-until (lambda () (near? (+ before 80) (width other a))))
      (check-equal? (list 1 0) (list (drawn-drags other) (drawn-drags page)))
      (layout:select! a)
      (test-browser:press! page "y")
      (check-equal? "yone" (text-of a))
      (check-equal? 0 (drawn-drags page))
      (check-compare near? before (width page a))
      (check-equal? '((layout-split:mouse-drag-divider "its page has gone"))
        (map (lambda (r) (list (condition-who r) (condition-message r)))
             (test-runner:reports-during (lambda () (test-browser:close! other)) 1)))
      (check-equal? '(() ()) (map attributes-of (list a b)))
      (test-browser:wait-for-applied page)
      (check-compare near? before (width page a)))))

(define (touch! type points)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchTouchEvent"
        (list (cons "type" type)
              (cons "touchPoints" (list->vector (map (lambda (at) (list (cons "x" (inexact (point-x at))) (cons "y" (inexact (point-y at))))) points))))))))

(test "a finger's tap on a divider is asked about and answered at once with no drag, and the next key runs"
  (let ([a (views:make (buffers:make (buffers:free-name "tapped") "one"))] [b (fresh "b")])
    (show! (row (atom a) (atom b)))
    (let ([at (centre (divider-before page b))] [from (posts)])
      (test-browser:call
        (lambda ()
          (cdp-call (page-session page) "Emulation.setTouchEmulationEnabled" (list (cons "enabled" #t) (cons "maxTouchPoints" 1)))))
      (touch! "touchStart" (list at))
      (touch! "touchEnd" '())
      (test-runner:wait-until (lambda () (= 1 (answers-since from "true")))
        (lambda () (relay (format "log.slice(~a).join(' | ')" from))))
      (check-equal? 1 (answers-since from "b.report.changes.length === 0"))
      (test-browser:call
        (lambda ()
          (cdp-call (page-session page) "Emulation.setTouchEmulationEnabled" (list (cons "enabled" #f)))))
      (settle!)
      (test-browser:press! page "x")
      (check-equal? "xone" (text-of a))
      (check-equal? '(() ()) (map attributes-of (list a b))))))

(define (touch-emulation! on?)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setTouchEmulationEnabled" (list (cons "enabled" on?) (cons "maxTouchPoints" 1))))))

(test "on a touch screen a finger drags a divider from its middle and from either edge of its room, as the mouse does"
  (let ([a (fresh "a")] [b (fresh "b")])
    (show! (row (atom a) (atom b)))
    (touch-emulation! #t)
    (test-browser:wait-for-applied page)
    (for-each
      (lambda (off)
        (let* ([at (centre (divider-before page b))] [before (width page a)] [from (posts)]
               [to (lambda (n) (make-point (+ (point-x at) off n) (point-y at)))])
          (touch! "touchStart" (list (to 0)))
          (for-each (lambda (n) (touch! "touchMove" (list (to n)))) '(10 25 40))
          (touch! "touchEnd" '())
          (test-runner:wait-until (lambda () (= 1 (answers-since from "true"))))
          (settle!)
          (check-compare near? (+ before 40) (width page a))))
      '(0 9 -9))
    (touch-emulation! #f)))

(define (sheet-rules)
  (evaluate page "[...document.querySelectorAll('tuna-split')].reduce((n, s) => n + s.shadowRoot.adoptedStyleSheets[0].cssRules.length, 0)"))

(test "a part of the chain taken away while the button is held ends the drag: the page answers once with no drag and gives up the lengths it reached, nothing is stored, and the next key runs"
  (let ([a (views:make (buffers:make (buffers:free-name "kept") "one"))] [b (fresh "b")] [c (fresh "c")])
    (show! (row (atom a) (atom b) (atom c)))
    (let* ([divider (divider-before page b)] [at (centre divider)] [before (width page a)] [from (posts)])
      (test-browser:press-button! page divider)
      (test-browser:move-pointer! page (moved at 40 0))
      (test-browser:move-pointer! page (moved at 80 0))
      (test-runner:wait-until (lambda () (near? (+ before 80) (width page a))))
      (check (> (sheet-rules) 0))
      (check-equal? '()
        (test-runner:shown-reports-during
          (lambda ()
            (layout:delete-part! (layout:view-node b))
            (test-runner:wait-until (lambda () (= 1 (answers-since from "true"))))
            (settle!))))
      (check-equal? (list 1 0 0) (list (answers-since from "b.report.changes === null") (sheet-rules) (drawn-drags page)))
      (check-compare near? (width page a) (- (width page c) 1))
      (check-equal? '() (test-runner:shown-reports-during (lambda () (test-browser:release-button! page))))
      (test-browser:press! page "x")
      (check-equal? (list "xone" '(() ()) 1) (list (text-of a) (map attributes-of (list a c)) (answers-since from "true"))))))

;; Chromium's debugging protocol takes no mouse pointer away, so the
;; event a browser raises when it does is raised in the page, for the
;; pointer of the press.
(evaluate page "(window.addEventListener('pointerdown', (e) => { window.__pressed = e.pointerId }, true), true)")

(define (cancel-pointer!)
  (evaluate page
    "(window.dispatchEvent(new PointerEvent('pointercancel', { pointerId: window.__pressed, pointerType: 'mouse', bubbles: true })), true)"))

(test "a pointer the browser takes away while the drag is followed ends it: the page answers once with no drag and gives up the lengths it reached, and the release that follows stores nothing"
  (let ([a (fresh "a")] [b (fresh "b")])
    (show! (row (atom a) (atom b)))
    (let* ([divider (divider-before page b)] [at (centre divider)] [before (map (lambda (v) (width page v)) (list a b))] [from (posts)])
      (test-browser:press-button! page divider)
      (test-browser:move-pointer! page (moved at 40 0))
      (test-browser:move-pointer! page (moved at 80 0))
      (test-runner:wait-until (lambda () (near? (+ (car before) 80) (width page a))))
      (cancel-pointer!)
      (test-runner:wait-until (lambda () (= 1 (answers-since from "true"))))
      (settle!)
      (check-equal? (list 1 0 0) (list (answers-since from "b.report.changes === null") (sheet-rules) (drawn-drags page)))
      (check-equal? before (map (lambda (v) (width page v)) (list a b)))
      (check-equal? '() (test-runner:shown-reports-during (lambda () (test-browser:release-button! page))))
      (check-equal? (list '(() ()) 1) (list (map attributes-of (list a b)) (answers-since from "true"))))))

(test "a pointer the browser takes away before the press's question is drawn leaves no drag to follow: the question is answered once with no drag, and the next key runs"
  (let ([a (views:make (buffers:make (buffers:free-name "taken") "one"))] [b (fresh "b")])
    (show! (row (atom a) (atom b)))
    (let ([at (centre (divider-before page b))] [before (width page a)] [from (posts)])
      (relay "holdStream()")
      (press-at! at)
      (drag-to! (moved at 60 0))
      (test-runner:wait-until (lambda () (= 1 (posts-since from "b.event && b.event.action === 'down'"))))
      (cancel-pointer!)
      (relay "sendStream()")
      (test-runner:wait-until (lambda () (= 1 (answers-since from "true"))))
      (release-at! (moved at 60 0))
      (test-runner:wait-until (lambda () (= 1 (posts-since from "b.event && b.event.action === 'up'"))))
      (settle!)
      (check-equal? (list 1 1 0) (list (answers-since from "true") (answers-since from "b.report.changes === null") (sheet-rules)))
      (check-compare near? before (width page a))
      (test-browser:press! page "x")
      (check-equal? (list "xone" '(() ())) (list (text-of a) (map attributes-of (list a b)))))))

(define (column . parts) (apply layout-split:container '((direction . column)) parts))

(test "a press whose divider a screen takes away, before Tuna has heard of the press, still keeps its moves from the page's pointer input, also over another part"
  (let ([a (fresh "a")] [b (fresh "b")] [c (fresh "c")] [d (fresh "d")])
    (show! (column (row (atom a) (atom b) (atom c)) (atom d)))
    (let* ([at (centre (divider-before page c))] [below (centre (part-element page d))] [from (posts)])
      (relay "hold('\"action\":\"down\"')")
      (press-at! at)
      (wait-held 1)
      (layout:delete-part! (layout:view-node c))
      (test-browser:wait-for-applied page)
      (check-equal? 2 (length (query page ".split-divider")))
      (drag-to! (moved below 0 -20))
      (drag-to! below)
      (check-equal? '("Stale click: what was clicked is gone")
        (map condition-message
             (test-runner:reports-during
               (lambda ()
                 (release-at! below)
                 (test-runner:wait-until (lambda () (= 1 (posts-since from "b.event && b.event.action === 'up'"))))
                 (relay "hold(null)")
                 (relay "send(0)"))
               1)))
      (settle!)
      (check-equal? 0 (posts-since from "b.event && b.event.type === 'pointer' && b.event.action === 'move'")))))
