(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (web) (views) (layout) (buffers) (document)
        (editing) (keys) (options) (ask) (modes) (text) (markdown) (chez-scheme) (views-test settled) (views-test box) (views-test prose) (views-test previews))

;; The region the page paints and how many line ends it marks.
(define early
  (string-append views-test/previews:script
    ";(() => { window.__region = () => [...(CSS.highlights.get('views-region') ?? [])].map((r) => r.toString()).join('|');"
    " window.__ends = (id) => document.getElementById('view-' + id).shadowRoot.querySelectorAll('#ends > i:not([hidden])').length; })();"))

(define page (test-browser:open (page-options [width 1000] [height 650]) early))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(options:set! ask:message-writer (lambda (message) (void)))

(define prose (buffers:make (buffers:free-name "prose") (views-test/prose:text 120)))

(define accented
  (buffers:make (buffers:free-name "accented")
    (list->string (map (lambda (c) (if (char=? c #\e) #\é c)) (string->list (views-test/prose:text 120))))))

(define (view) (layout:selected-view))

(define (settle!) (views-test/settled:settle! page (views:id (view))))

(define (show! b point)
  (layout:switch-to-buffer b)
  (views:set-mark! (view) #f)
  (views:set-point! (view) point)
  (test-browser:wait-for-applied page)
  (evaluate "document.fonts.ready.then(() => true)")
  (settle!))

(define (caret) (views-test/previews:caret page (view)))

(define (delay! ms) (views-test/previews:delay! page ms))

(define (keys-js keys)
  (string-append "["
    (apply string-append
      (map (lambda (k i) (string-append (if (= i 0) "" ",") (if (pair? k) (format "[~s,true]" (car k)) (format "~s" k))))
           keys (iota (length keys))))
    "]"))

;; The caret each key showed, read FRAMES frames after it: where it
;; stood when the key went, and after each frame.
(define (press-every keys frames)
  (vector->list (evaluate (format "window.__keys(~a, ~a, ~a)" (views:id (view)) (keys-js keys) frames))))

(define (wait-for-inputs!) (views-test/previews:wait-for-inputs! page (view)))

;; Where the caret stands after each key with no input pending: the
;; confirmed carets the shown ones are held to.
(define (tuna-key k)
  (let ([name (cdr (assoc (if (pair? k) (car k) k)
                          '(("ArrowDown" . "<down>") ("ArrowUp" . "<up>") ("ArrowRight" . "<right>") ("ArrowLeft" . "<left>")
                            ("End" . "<end>") ("Home" . "<home>"))))])
    (if (pair? k) (string-append "S-" name) name)))

(define (confirmed-carets keys)
  (let loop ([keys keys] [acc '()])
    (if (null? keys)
        (reverse acc)
        (begin
          (test-browser:press! page (tuna-key (car keys)))
          (settle!)
          (loop (cdr keys) (cons (caret) acc))))))

(define (shown-after-each seen frames)
  (let loop ([seen seen] [acc '()])
    (if (null? seen)
        (reverse acc)
        (loop (list-tail seen (+ frames 1))
              (cons (or (find vector? (list-head (cdr seen) frames)) (car seen)) acc)))))

(define at views-test/previews:at)

;; What was seen at the frames after the keys, not as each key went; a
;; frame a screen came in before the reading is not what the page drew.
(define (framed seen frames)
  (let loop ([seen seen] [k 0] [acc '()])
    (cond
      [(null? seen) (reverse acc)]
      [(or (= (mod k (+ frames 1)) 0) (equal? (car seen) "unseen")) (loop (cdr seen) (+ k 1) acc)]
      [else (loop (cdr seen) (+ k 1) (cons (car seen) acc))])))

(define (downs n) (map (lambda (i) "ArrowDown") (iota n)))

(define places views-test/previews:places)

;; Every caret shown at a frame is inside the view, and stands where Tuna
;; puts the cursor after some of the keys pressed so far, never going
;; back: a key that cannot be shown yet waits for a screen, and never
;; shows a wrong place. Once Tuna has run them all, the caret is where
;; it stands after them with nothing pending. How many keys showed
;; before Tuna had run the first.
(define (check-motion! b start keys)
  (show! b start)
  (delay! 800)
  (let* ([before (caret)] [seen (press-every keys 2)] [frames (framed seen 2)])
    (wait-for-inputs!)
    (delay! 0)
    (check-equal? '() (filter (lambda (c) (not (and (vector? c) (vector-ref c 2)))) frames))
    (let ([moved (views:point (view))] [last (caret)])
      (show! b start)
      (let* ([confirmed (cons before (confirmed-carets keys))] [ks (places frames confirmed)])
        (check-equal? '() (filter (lambda (k) (not k)) ks))
        (check (views-test/previews:same? (list-ref confirmed (length keys)) last))
        (check-equal? moved (views:point (view)))
        ;; Within 800 ms, before Tuna has run any, the first keys each
        ;; showed as they went.
        (let ([shown (min 10 (length keys))])
          (check-equal? (map (lambda (i) (+ i 1)) (iota shown)) (list-head (places (shown-after-each seen 2) confirmed) shown)))))))

(define (scroll-top) (evaluate (format "scrollBox(document.getElementById('view-~a')).scrollTop" (views:id (view)))))

(define (mouse! type x y . more)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchMouseEvent"
        (append (list (cons "type" type) (cons "x" (inexact x)) (cons "y" (inexact y))) more)))))

(define (view-centre)
  (vector->list
    (evaluate (format "(() => { const r = document.getElementById('view-~a').getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; })()"
                      (views:id (view))))))

(define (rested?)
  (evaluate "window.__relay.log.some((b) => { try { return JSON.parse(b).report?.rest === true; } catch (e) { return false; } })"))

(test "Down every two frames at 800 ms shows each move at once, inside the view across two of its edges, where Tuna then puts it, in wrapped prose"
  (check-motion! prose 1 (downs 60)))

(test "Down every two frames at 800 ms in accented prose"
  (check-motion! accented 1 (downs 60)))

(test "Up back across the edge it came down through"
  (show! prose 1)
  (for-each (lambda (k) (test-browser:press! page "<down>")) (iota 40))
  (settle!)
  (check-motion! prose (views:point (view)) (map (lambda (i) "ArrowUp") (iota 40))))

(test "Right, Left, End and Home show at once where Tuna puts them"
  (check-motion! prose 1 '("ArrowRight" "ArrowRight" "End" "ArrowRight" "ArrowRight" "End" "Home" "ArrowLeft" "ArrowLeft" "ArrowLeft")))

(test "a wheel while moves are pending keeps the view where the hand left it, though the moves come after"
  (show! prose 1)
  (delay! 800)
  (press-every (downs 6) 2)
  (evaluate "(window.__relay.log.splice(0), true)")
  (let ([at (view-centre)])
    (mouse! "mouseWheel" (car at) (cadr at) (cons "deltaX" 0) (cons "deltaY" 1400)))
  (test-runner:wait-until rested?)
  (let ([left (scroll-top)])
    (check (> left 1000))
    (wait-for-inputs!)
    (delay! 0)
    (check-equal? left (scroll-top))))

;; Each post waits for a free connection, six at most to one server, so
;; facts told for every frame of a held key queue the answers Tuna waits
;; on behind them.
(test "Down held before Tuna has run any keeps the view on the caret shown and posts no facts for it"
  (show! prose 1)
  (delay! 800)
  (evaluate "(window.__relay.log.splice(0), window.__relay.holdStream())")
  (press-every (downs 40) 2)
  (let ([reports (evaluate "window.__relay.log.filter((b) => b.startsWith('{\"report\"')).length")] [top (scroll-top)])
    (evaluate "(window.__relay.sendStream(), true)")
    (wait-for-inputs!)
    (delay! 0)
    (check (> top 0))
    (check-equal? 0 reports)))

(define (region) (list (evaluate "window.__region()") (evaluate (format "window.__ends(~a)" (views:id (view))))))

(define (keydown! key shift)
  (evaluate (format "(document.activeElement.dispatchEvent(new KeyboardEvent('keydown', { key: ~s, code: ~s, shiftKey: ~a, bubbles: true, cancelable: true })), true)"
                    key key (if shift "true" "false"))))

;; Each key held at 800 ms shows the region it leaves at once, where Tuna
;; then draws it.
(define (check-region! b start keys)
  (show! b start)
  (delay! 800)
  (let ([shown (let loop ([keys keys] [acc '()])
                 (if (null? keys)
                     (reverse acc)
                     (begin (keydown! (caar keys) (cdar keys)) (loop (cdr keys) (cons (region) acc)))))])
    (wait-for-inputs!)
    (delay! 0)
    (show! b start)
    (check-equal? (let loop ([keys keys] [acc '()])
                    (if (null? keys)
                        (reverse acc)
                        (begin
                          (test-browser:press! page (tuna-key (if (cdar keys) (list (caar keys)) (caar keys))))
                          (settle!)
                          (loop (cdr keys) (cons (region) acc)))))
                  shown)))

(test "Shift with a motion bound to nothing with Shift sets the mark and shows the region at once, over its text and each line end it holds; a motion without Shift then takes the mark away"
  (check-region! prose 3 '(("ArrowRight" . #t) ("ArrowRight" . #t) ("ArrowDown" . #t) ("ArrowDown" . #t) ("ArrowDown" . #t)
                           ("ArrowUp" . #t) ("End" . #t) ("ArrowLeft" . #f) ("ArrowLeft" . #f))))

(define clusters (buffers:make (buffers:free-name "clusters") "ae\x301;b\x1F468;\x200D;\x1F469;\x200D;\x1F467;c\nnext\n"))

(test "Right and Left step over a grapheme cluster whole, as Tuna does, and across a line's end"
  (check-motion! clusters 1 '("ArrowRight" "ArrowRight" "ArrowRight" "ArrowRight" "ArrowRight" "ArrowRight" "ArrowRight"
                              "ArrowLeft" "ArrowLeft" "ArrowLeft" "ArrowLeft")))

(define (line-start b n) (document:line-start (buffers:document b) n))

;; Where the character K of the line that starts at START is laid.
(define (char-point start k)
  (vector->list
    (evaluate (format (string-append "(() => { const v = document.getElementById('view-~a');"
                                     " const line = v.querySelector('.line[data-tuna-at=\"t~a\"]');"
                                     " const r = document.createRange(); r.setStart(line.firstChild, ~a); r.setEnd(line.firstChild, ~a + 1);"
                                     " const b = r.getBoundingClientRect(); return [b.left + 1, (b.top + b.bottom) / 2]; })()")
                      (views:id (view)) start k k))))

(define (mouse-at! type at buttons)
  (mouse! type (car at) (cadr at) (cons "button" "left") (cons "buttons" buttons) (cons "clickCount" 1)))

(define (click! at)
  (mouse-at! "mousePressed" at 1)
  (mouse-at! "mouseReleased" at 0))

(test "a click shows the caret where it lands at once, and Down held after it shows each move at once"
  (let ([spot #f] [downs (downs 8)])
    (show! prose 1)
    (set! spot (char-point (line-start prose 5) 10))
    (delay! 800)
    (click! spot)
    (let* ([clicked (caret)] [seen (press-every downs 2)])
      (wait-for-inputs!)
      (delay! 0)
      (show! prose 1)
      (click! spot)
      (settle!)
      (let ([confirmed (cons (caret) (confirmed-carets downs))])
        (check (views-test/previews:same? (car confirmed) clicked))
        (check-equal? (map (lambda (i) (+ i 1)) (iota 8)) (places (shown-after-each seen 2) confirmed))))))

;; A press, a move right, a move back past the press and a release, each
;; read as it goes: the caret and region at each, and where Tuna puts
;; them with each run before the next.
(define (drag! points settle)
  (let loop ([steps (list (cons "mousePressed" 1) (cons "mouseMoved" 1) (cons "mouseMoved" 1) (cons "mouseReleased" 0))]
             [points points] [acc '()])
    (if (null? steps)
        (reverse acc)
        (begin
          (mouse-at! (caar steps) (car points) (cdar steps))
          (settle)
          (loop (cdr steps) (if (null? (cdr points)) points (cdr points)) (cons (list (at (caret)) (region)) acc))))))

(test "a drag shows its region at once as it goes, back past the press too, where Tuna then puts it"
  (show! prose 1)
  (let* ([start (line-start prose 5)]
         [points (list (char-point start 20) (char-point (line-start prose 6) 5) (char-point start 4) (char-point start 4))])
    (delay! 800)
    ;; Chromium joins the moves of one frame into one.
    (let ([shown (drag! points (lambda () (evaluate "new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(() => done(true))))")))])
      (wait-for-inputs!)
      (delay! 0)
      (show! prose 1)
      (check-equal? (drag! points settle!) shown))))

;; An empty line has one place, and no text for the pointer to be in.
(for-each
  (lambda (name mode text)
    (let ([b (buffers:make (buffers:free-name name) text)])
      (define (point-in line)
        (vector->list
          (evaluate (format (string-append "(() => { const r = document.querySelectorAll('#view-~a .line')[~a].getBoundingClientRect();"
                                           " return [r.left + 20, (r.top + r.bottom) / 2]; })()")
                            (views:id (view)) line))))
      (define (check-drag! path)
        (show! b 0)
        (let ([points (map point-in path)])
          (delay! 800)
          (let ([shown (drag! points (lambda () (evaluate "new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(() => done(true))))")))])
            (wait-for-inputs!)
            (delay! 0)
            (show! b 0)
            (check-equal? (drag! points settle!) shown))))
      (test (string-append "a press on an empty line, and a drag from, across and onto one, show at once in " name)
        (modes:set-major-mode mode b)
        (check-drag! '(1 1 1 1))
        (check-drag! '(0 1 2 2))
        (check-drag! '(1 2 1 1))
        (check-drag! '(2 0 1 1)))))
  '("plain text" "Markdown" "Scheme")
  (list text:mode markdown:mode chez-scheme:mode)
  '("one\n\nthree words here\n" "# Title\n\nSome **bold** text.\n" "(define x 1)\n\n(define s \"a string\")\n"))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
