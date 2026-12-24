#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (web) (views) (layout) (buffers) (document)
        (editing) (echo-area) (options) (design-tokens) (fira-code) (web-test relay) (views-test settled) (views-test box) (views-test reader))

(define early
  (string-append web-test/relay:script
    ";(() => { window.__errors = []; window.addEventListener('error', (e) => window.__errors.push(String(e.message))); })();"
    views-test/reader:script))

(define page (test-browser:open (page-options [width 700] [height 600]) early))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

;; Code in a font that draws != and -> and others each as one joined
;; glyph: an element between the two characters would part them.
(define code "if (a != b && c >= d) { return x -> y; } // www === fi <= ffi => |> <!-- --> ::: ")

(define b
  (buffers:make (buffers:free-name "joined")
    (apply string-append (map (lambda (i) (format "~a ~a\n" (+ i 1) (apply string-append (make-list 3 code)))) (iota 30)))))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define id (views:id v))

(define doc (buffers:document b))

(define (settle!) (views-test/settled:settle! page id))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (line-start n) (document:line-start doc n))

(define (cursor) (car (views:cursors v)))

(define (source) (views-test/reader:plain b))

(define (boxes) (evaluate (views-test/reader:call "boxes" id (source))))

(define (shown!)
  (test-browser:wait-for-applied page)
  (settle!))

(evaluate "document.fonts.ready.then(() => true)")
(settle!)

(test "the view's text is set in the font that joins these characters"
  (check (evaluate "document.fonts.check('15px \"Fira Code\"')"))
  (check-equal? "\"Fira Code\"" (evaluate (format "getComputedStyle(document.querySelector('#view-~a .line')).fontFamily.split(',')[0].trim()" id)))
  (check-equal? "normal" (evaluate (format "getComputedStyle(document.querySelector('#view-~a .line')).fontVariantLigatures" id))))

(test "no box of the text moves as a cursor goes through joined characters and row ends, on either side, as more cursors come, and as none is shown"
  (views:set-point! v (line-start 1))
  (shown!)
  (let ([still (boxes)] [moved 0])
    (check (> (vector-length still) 2000))
    (do ([p (+ (line-start 2) 1) (+ p 1)]) ((= p (+ (line-start 2) 120)))
      (views:set-point! v p)
      (shown!)
      (unless (equal? still (boxes)) (set! moved (+ moved 1))))
    (check-equal? 0 moved)
    (views:set-cursor-side! (cursor) -1)
    (views:add-cursor! v (+ (line-start 3) 10))
    (views:add-cursor! v (+ (line-start 4) 85))
    (shown!)
    (check-equal? 3 (evaluate (format "document.getElementById('view-~a').shadowRoot.querySelectorAll('#carets > i:not([hidden])').length" id)))
    (check (equal? still (boxes)))
    (views:set-option! v views:cursor-visible #f)
    (shown!)
    (check-equal? 0 (evaluate (format "document.getElementById('view-~a').shadowRoot.querySelectorAll('#carets > i:not([hidden])').length" id)))
    (check (equal? still (boxes)))
    (views:remove-option! v views:cursor-visible)
    (for-each (lambda (c) (views:remove-cursor! v c)) (cdr (views:cursors v)))
    (shown!)))

(test "moves by rows through joined characters land where the reader lands them"
  (views:set-point! v (+ (line-start 2) 9))
  (shown!)
  (let loop ([k 0] [goal 'null])
    (when (< k 12)
      (let* ([from (list (views:point v) (views:cursor-side (cursor)))]
             [want (evaluate (views-test/reader:call "move" id (source) (car from) (cadr from) goal (if (< k 8) 1 -1)))])
        (test-browser:press! page (if (< k 8) "<down>" "<up>"))
        (settle!)
        (check-equal? (list (field want "pos") (field want "side")) (list (views:point v) (views:cursor-side (cursor))))
        (loop (+ k 1) (field want "x"))))))

(test "the page reported no error"
  (check-equal? '#() (evaluate "window.__errors")))
