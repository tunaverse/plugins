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

;; The reader's place is a position in the text and where it stands. An
;; edit at the line's start moves every later position by what it put in
;; or took out, and the text there must stand where it stood.
(define (edits-hold b)
  (let* ([p (pinned)] [was (stands b p)] [moved '()])
    (define (held! what p)
      (unless (still? was (stands b p)) (set! moved (cons (list what was (stands b p)) moved))))
    (press! "x")
    (held! 'typed (+ p 1))
    (press! "DEL")
    (held! 'deleted p)
    (press! "y")
    (press! "C-/")
    (held! 'undone p)
    (do ([k 1 (+ k 1)]) ((> k 20))
      (press! "z")
      (held! (list 'key k) (+ p k)))
    (do ([k 1 (+ k 1)]) ((> k 20)) (test-browser:press! page "DEL"))
    (press! "C-a")
    (held! 'restored p)
    (reverse moved)))

(define cut (buffers:make (buffers:free-name "cut") (string-append (views-test/one-line:text 750000) "\n")))

(test "in two windows on one line cut into pieces, a character typed, deleted and undone at the line's start in one leaves the text the other shows where it stood, twenty keys running"
  (show! cut)
  (wheel-by! reading 30000)
  (check (> (first-shown cut) 50000))
  (check (> (scroll-top reading) 20000))
  (check-equal? '() (edits-hold cut)))

(define whole-line
  (buffers:make (buffers:free-name "whole") (string-append "first\n" (views-test/one-line:text (- wrap-whole-length 100)) "\nlast\n")))

(test "so it does in a line drawn whole, a row of the view far taller than the view"
  (show! whole-line)
  (wheel-by! reading 300)
  (check (> (first-shown whole-line) 1000))
  (check-equal? 0 (evaluate (format "document.querySelectorAll('#view-~a [data-tuna-piece]').length" (views:id reading))))
  (views:set-point! typing (document:line-start (buffers:document whole-line) 2))
  (test-browser:wait-for-applied page)
  (settle! typing)
  (check-equal? '() (edits-hold whole-line)))

;; Ten positions short of the longest line drawn whole: the eleventh
;; key typed into it cuts it into pieces, whose rows the page then lays
;; out piece by piece, and the tenth deletion after twenty keys makes it
;; one row again.
(define crossing
  (buffers:make (buffers:free-name "crossing")
    (string-append "first\n" (views-test/one-line:text (- wrap-whole-length 11)) "\nlast\n")))

(define (pieces v) (evaluate (format "document.querySelectorAll('#view-~a [data-tuna-piece]').length" (views:id v))))

(test "a reader inside a line drawn whole keeps its text where it stood at every key while another window's typing cuts the line into pieces, and at every deletion that makes it one row again"
  (show! crossing)
  (wheel-by! reading 300)
  (check (> (first-shown crossing) 1000))
  (check-equal? 0 (pieces reading))
  (views:set-point! typing (document:line-start (buffers:document crossing) 2))
  (test-browser:wait-for-applied page)
  (settle! typing)
  (let* ([p (pinned)] [was (stands crossing p)] [moved '()])
    (define (held! what p)
      (unless (still? was (stands crossing p)) (set! moved (cons (list what was (stands crossing p)) moved))))
    (do ([k 1 (+ k 1)]) ((> k 20))
      (press! "z")
      (held! (list 'key k) (+ p k)))
    (check (< 0 (pieces reading)))
    (do ([k 19 (- k 1)]) ((< k 0))
      (press! "DEL")
      (held! (list 'deleted k) (+ p k)))
    (check-equal? 0 (pieces reading))
    (check-equal? '() (reverse moved))))

(test "where the text the reader's place names is taken out, what stood after it stands where it stood"
  (show! cut)
  (wheel-by! reading 30000)
  (let* ([p (pinned)] [was (stands cut p)] [from (- p 700)] [to (+ p 300)])
    (buffers:replace! cut from to "")
    (test-browser:wait-for-applied page)
    (settle! reading)
    (check (still? was (stands cut from)))
    (press! "C-/")))

(test "the page reported no error"
  (check-equal? '#() (evaluate "window.__errors")))
