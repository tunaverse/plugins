#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (web) (views) (layout) (layout-split) (buffers) (document)
        (editing) (undo) (echo-area) (options) (views rows) (web-test relay) (views-test settled) (views-test box) (views-test reader)
        (views-test one-line))

(define early
  (string-append web-test/relay:script
    ";(() => { window.__errors = []; window.addEventListener('error', (e) => window.__errors.push(String(e.message))); })();"
    views-test/reader:script))

(define page (test-browser:open (page-options [width 900] [height 800]) early))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (settle! v) (views-test/settled:settle! page (views:id v)))

(define (relay js) (evaluate (string-append "window.__relay." js)))

;; Two windows on B, one above the other: the typing one, which is
;; selected and shows the buffer's start, and the reading one.
(define typing #f)
(define reading #f)

(define (show! b)
  (unless reading
    (layout:switch-to-buffer b)
    (set! typing (layout:selected-view))
    (test-browser:press! page "C-x 2")
    (test-browser:wait-for-applied page)
    (set! reading (car (remq typing (layout:views)))))
  (layout:select! reading)
  (layout:switch-to-buffer b)
  (layout:select! typing)
  (layout:switch-to-buffer b)
  (views:set-point! typing 1)
  (test-browser:wait-for-applied page)
  (evaluate "document.fonts.ready.then(() => true)")
  (settle! typing)
  (settle! reading))

(define (source b) (views-test/reader:plain b))

(define (scroll-top v)
  (evaluate (format "scrollBox(document.getElementById('view-~a')).scrollTop" (views:id v))))

(define (wheel! v dx dy)
  (let ([box (test-browser:call (lambda () (element-box (car (page-query page (format "#view-~a" (views:id v)))))))])
    (test-browser:call
      (lambda ()
        (page-wheel! page (make-point (+ (rectangle-x box) 200) (+ (rectangle-y box) 100)) dx dy)))))

;; The wheel is turned until the view has gone PX, and the scroll has
;; come to rest and been told.
(define (wheel-by! v px)
  (do ([k 0 (+ k 1)]) ((= k (quotient (abs px) 300)))
    (wheel! v 0 (if (> px 0) 300 -300)))
  (evaluate
    (format (string-append
              "(async () => { const v = document.getElementById('view-~a');"
              " for (let last = -1; scrollBox(v).scrollTop !== last;) { last = scrollBox(v).scrollTop;"
              "   for (let i = 0; i < 5; i++) await new Promise((done) => requestAnimationFrame(done)); }"
              " return true; })()")
            (views:id v)))
  (settle! v))

;; The first position of the text the reading view shows, by the
;; reader's own account of the page.
(define (first-shown b)
  (vector-ref (evaluate (views-test/reader:call "shown" (views:id reading) (source b))) 0))

;; The position the reading view's page last told its reader's place
;; by: the start of the first row of text it showed whole.
(define (pinned)
  (evaluate
    (format (string-append
              "(() => { const told = window.__relay.log.map((b) => JSON.parse(b).report)"
              ".filter((r) => r && r.type === 'view' && r.id === ~a && r.pin); return told[told.length - 1].pin.rows[0]; })()")
            (views:id reading))))

;; Where the caret of POS would stand in the reading view: how far below
;; the view's top edge, and how far from its left.
(define (stands b pos)
  (let ([c (evaluate (views-test/reader:call "caret" (views:id reading) (source b) pos 1))]
        [top (evaluate (format "(() => { const r = scrollBox(document.getElementById('view-~a')).getBoundingClientRect(); return [r.left, r.top]; })()"
                               (views:id reading)))])
    (and (pair? c) (list (- (field c "x") (vector-ref top 0)) (- (field c "top") (vector-ref top 1))))))

(define (still? a b) (and a b (< (abs (- (cadr a) (cadr b))) 0.02)))

(define (press! keys)
  (test-browser:press! page keys)
  (settle! reading))

(define cut (buffers:make (buffers:free-name "cut") (string-append (views-test/one-line:text 750000) "\n")))

(define whole-line
  (buffers:make (buffers:free-name "whole")
    (string-append "first\n"
                   (apply string-append (map (lambda (i) (string-append (views-test/one-line:text (- wrap-whole-length 100)) "\n")) (iota 6)))
                   "last\n")))

(define below (buffers:make (buffers:free-name "below") (string-append "first\n" (views-test/one-line:text 750000) "\n")))

(define (point! v position)
  (views:set-point! v position)
  (test-browser:wait-for-applied page)
  (settle! v))

(test "where lines do not wrap, an edit at the start of a line cut across moves the text a reader far along it shows by the width of what was typed and no more, and a line put in above that line moves its text no way sideways"
  (show! below)
  (buffers:with-buffer below (options:set-local! views:wrap-lines #f))
  (test-browser:wait-for-applied page)
  (settle! typing)
  (settle! reading)
  (do ([k 0 (+ k 1)]) ((= k 60)) (wheel! reading 300 0))
  (settle! reading)
  (let* ([left (evaluate (format "scrollBox(document.getElementById('view-~a')).scrollLeft" (views:id reading)))]
         [p (first-shown below)]
         [was (stands below p)]
         [ch (evaluate (format "(() => { const c = document.createElement('canvas').getContext('2d'); c.font = getComputedStyle(document.getElementById('view-~a')).font; return c.measureText('0').width; })()"
                               (views:id reading)))])
    (check (> left 10000))
    (check (> p 1000))
    (point! typing (document:line-start (buffers:document below) 2))
    (press! "x")
    (let ([now (stands below (+ p 1))])
      (check (< (abs (- (car now) (car was) ch)) 0.6))
      (check (still? was now)))
    (press! "DEL")
    (point! typing 1)
    (press! "RET")
    (let ([now (stands below (+ p 1))])
      (check (< (abs (- (car now) (car was))) 0.6))
      (check (< 10 (- (cadr now) (cadr was)) 30)))
    (press! "DEL"))
  (buffers:with-buffer below (options:unset-local! views:wrap-lines))
  (test-browser:wait-for-applied page))

;; Every frame from before the held screen reaches the page until the
;; page is at rest: where the caret of POS stands in the reading view,
;; or null in a frame that does not lay that text out. The text the
;; page showed before the screen is the source's too, a character on.
(define (film-js b pos)
  (format (string-append
            "(() => { window.__film = []; const view = document.getElementById('view-~a');"
            " const frame = () => { let y = null;"
            "   try { const c = window.__reader.caret(view, ~a, ~a, 1); if (c) y = c.top - scrollBox(view).getBoundingClientRect().top; } catch (e) {}"
            "   window.__film.push(y); if (window.__filming) requestAnimationFrame(frame); };"
            " window.__filming = true; requestAnimationFrame(frame); return true; })()")
          (views:id reading) (json->string (source b)) pos))

(test "a reader who turns the wheel while an edit's screen is on its way finds the text where the wheel left it, in every frame from the screen's arrival on"
  (show! cut)
  (wheel-by! reading 30000)
  (let ([top (scroll-top reading)])
    (relay "holdStream()")
    (let ([size (document:length (buffers:document cut))])
      (evaluate "document.body.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: 'x', code: 'KeyX' }))")
      (test-runner:wait-until (lambda () (= (+ size 1) (document:length (buffers:document cut))))))
    (let ([told (evaluate "window.__relay.log.length")])
      (wheel! reading 0 -300)
      (wheel! reading 0 -300)
      (evaluate
        (format (string-append
                  "(async () => { const v = document.getElementById('view-~a');"
                  " for (let last = -1; scrollBox(v).scrollTop !== last;) { last = scrollBox(v).scrollTop;"
                  "   for (let i = 0; i < 5; i++) await new Promise((done) => requestAnimationFrame(done)); }"
                  " return true; })()")
                (views:id reading)))
      ;; The rest is told, and taken, while the edit's screen waits.
      (test-runner:wait-until (lambda () (> (evaluate "window.__relay.log.length") told)))
      (test-runner:wait-for-batch))
    ;; The page still shows the text as it was, and has told where the
    ;; wheel left its reader, by a position in that text: one less than
    ;; the same character's in the buffer, which holds the edit.
    (let* ([went (- (scroll-top reading) top)] [p (pinned)] [want (cadr (stands cut (+ p 1)))])
      (check (< went -100))
      (evaluate (film-js cut (+ p 1)))
      (relay "sendStream()")
      (test-browser:wait-for-applied page)
      (settle! reading)
      (evaluate "new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(() => { window.__filming = false; done(true); })))")
      (let ([seen (vector->list (evaluate "window.__film"))])
        (check (pair? seen))
        (check-equal? '() (filter (lambda (y) (not (and (number? y) (<= (abs (- y want)) 0.02)))) seen))))
    (press! "C-/")))

(define (click-at! x y)
  (for-each
    (lambda (type buttons)
      (test-browser:call
        (lambda ()
          (cdp-call (page-session page) "Input.dispatchMouseEvent"
            (list (cons "type" type) (cons "x" x) (cons "y" y) (cons "button" "left") (cons "buttons" buttons) (cons "clickCount" 1))))))
    '("mousePressed" "mouseReleased") '(1 0)))

(define (caret-in-view? v)
  (evaluate
    (format (string-append
              "(() => { const v = document.getElementById('view-~a'); const c = caretOf(v);"
              " if (c === null) return false;"
              " const a = v.getBoundingClientRect(); const r = c.getBoundingClientRect();"
              " return r.top >= a.top && r.bottom <= a.bottom; })()")
            (views:id v))))

(test "at a hand's rest inside a row taller than the view, a point the view shows stays where it is, and one it has left comes into view"
  (show! whole-line)
  (layout:select! reading)
  (wheel-by! reading 300)
  (let ([box (test-browser:call (lambda () (element-box (car (page-query page (format "#view-~a" (views:id reading)))))))])
    (click-at! (+ (rectangle-x box) 300) (+ (rectangle-y box) (quotient (exact (round (rectangle-height box))) 2)))
    (test-browser:wait-for-applied page)
    (settle! reading)
    (let ([clicked (views:point reading)])
      (check (caret-in-view? reading))
      (wheel! reading 0 40)
      (wheel-by! reading 0)
      (check-equal? clicked (views:point reading))
      (check (caret-in-view? reading))
      (wheel-by! reading 1200)
      (check (not (= clicked (views:point reading))))
      (check (caret-in-view? reading))
      (check (< clicked (views:point reading)))))
  (layout:select! typing))

(test "the page reported no error"
  (check-equal? '#() (evaluate "window.__errors")))
