#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (tables) (views) (layout) (layout-split) (buffers)
        (document) (editing) (options) (web-test relay) (views-test settled) (views-test box))

(define options (page-options [width 1000] [height 700] [color-scheme (color-scheme light)]))

(define page (test-browser:open options web-test/relay:script))

(views-test/box:install! page)

(define (evaluate-in page js) (views-test/settled:evaluate page js))

(define (evaluate js) (evaluate-in page js))

(evaluate views-test/settled:install-js)

(define (settle! v) (views-test/settled:settle! page (views:id v)))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

;; Every line is as long as every other, so a position names the same
;; line and column after a rewrite. Each rewrite differs from the last
;; in the end of every line, so it takes every row but the first; the
;; ends hold the same letters in another order, so every line is as wide
;; as it was and wraps as it did, in whatever font.
(define (text rows width tail)
  (apply string-append
    (map (lambda (i)
           (string-append (if (< i 100) (if (< i 10) "00" "0") "") (number->string i) " " (make-string 100 #\z)
                          (apply string-append (make-list (quotient (- width 100) 2) tail)) "\n"))
         (iota rows))))

(define tails '("ab" "ba"))

(define (rewrite! b width)
  (let ([points (map (lambda (v) (cons v (views:point v))) (views:showing b))])
    (set! tails (reverse tails))
    (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) (text 200 width (car tails)))
    (for-each (lambda (p) (views:set-point! (car p) (cdr p))) points)))

(define (position b line column) (+ (document:line-start (buffers:document b) line) column))

(define (make-wide name)
  (let ([b (buffers:make (buffers:free-name name) (text 200 300 "ab"))])
    (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
    b))

(define (view-js-in page v expression)
  (evaluate-in page (format "(() => { const view = document.getElementById('view-~a'); return ~a; })()" (views:id v) expression)))

(define (view-js v expression) (view-js-in page v expression))

(define (offsets-in page v) (vector->list (view-js-in page v "[scrollBox(view).scrollLeft, scrollBox(view).scrollTop]")))

(define (offsets v) (offsets-in page v))

(define (caret-in-in page v)
  (view-js-in page v "caretOf(view).getBoundingClientRect().left - scrollBox(view).getBoundingClientRect().left - scrollBox(view).clientLeft"))

(define (caret-in v) (caret-in-in page v))

(define (caret-at-in page v)
  (vector->list
    (view-js-in page v
      (string-append "(() => { const c = caretOf(view).getBoundingClientRect(); const r = scrollBox(view).getBoundingClientRect();"
                     " return [c.left - r.left - scrollBox(view).clientLeft, c.top - r.top - scrollBox(view).clientTop]; })()"))))

(define (near? a b) (for-all (lambda (x y) (< (abs (- x y)) 1)) a b))

(define (margin v) (view-js v "parseFloat(getComputedStyle(scrollBox(view)).scrollPaddingLeft)"))

(define (text-edge v) (view-js v "parseFloat(getComputedStyle(scrollBox(view)).paddingLeft)"))

(define (box-width v) (view-js v "scrollBox(view).clientWidth"))

(define (mouse! type x y . more)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchMouseEvent"
        (append (list (cons "type" type) (cons "x" (inexact x)) (cons "y" (inexact y))) more)))))

(define (posts) (evaluate "window.__relay.log.length"))

(define (rests-from from v)
  (filter (lambda (item) (and item (equal? "view" (field item "type")) (eqv? (views:id v) (field item "id")) (field item "rest")))
          (map (lambda (body) (field (string->json body) "report"))
               (vector->list (evaluate (format "window.__relay.log.slice(~a)" from))))))

;; A hand's scroll makes the view's place only once Tuna has taken its
;; rest, so a wheel is awaited until then.
(define (wheel! v dx dy)
  (let ([from (posts)]
        [at (vector->list (view-js v "(() => { const r = view.getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; })()"))])
    (mouse! "mouseWheel" (car at) (cadr at) (cons "deltaX" dx) (cons "deltaY" dy))
    (test-runner:wait-until (lambda () (pair? (rests-from from v))))
    (settle! v)))

(define (show! b)
  (layout:switch-to-buffer b)
  (let ([v (layout:selected-view)])
    (test-browser:wait-for-applied page)
    (evaluate "document.fonts.ready.then(() => true)")
    (settle! v)
    v))

(define (rewrites-hold? v b n)
  (let ([before (offsets v)])
    (let loop ([k 0] [held '()])
      (cond
        [(= k n) (list before (reverse held))]
        [else
         (rewrite! b 300)
         (settle! v)
         (loop (+ k 1) (cons (offsets v) held))]))))

(define (wheel-caret-to! v at)
  (wheel! v (exact (round (- (caret-in v) at))) 0))

(define (open-on v)
  (let ([opened (test-browser:open options)])
    (views-test/box:install! opened)
    (evaluate-in opened views-test/settled:install-js)
    (evaluate-in opened "document.fonts.ready.then(() => true)")
    (views-test/settled:settle! opened (views:id v))
    opened))

(define wide (make-wide "wide"))

(test "where lines do not wrap, a view a hand left across and down, with the cursor in it, moves neither way when all its text is replaced and point put back, three times running"
  (let ([v (show! wide)])
    (views:set-point! v (position wide 100 60))
    (settle! v)
    (wheel! v 300 120)
    (check (< 0 (caret-in v) (box-width v)))
    (let ([held (rewrites-hold? v wide 3)])
      (check (> (car (car held)) 0))
      (check-equal? (list (car held) (car held) (car held)) (cadr held)))))

(test "nor when the hand left the caret inside the sideways margin: the view is not taken to its start"
  (let ([v (layout:selected-view)])
    (wheel-caret-to! v 30)
    (check (< 0 (caret-in v) (margin v)))
    (let ([held (rewrites-hold? v wide 3)])
      (check (> (car (car held)) 0))
      (check-equal? (list (car held) (car held) (car held)) (cadr held)))))

(test "from a hand's place a cursor walked left keeps the view still while its caret is in view; once it leaves, the view follows by the least move and keeps the sideways margin at every key after"
  (let* ([v (layout:selected-view)] [start (car (offsets v))] [lo (margin v)])
    (let loop ([k 0] [walked '()])
      (cond
        [(< k 12)
         (test-browser:press! page "C-b")
         (settle! v)
         (loop (+ k 1) (cons (list (car (offsets v)) (caret-in v)) walked))]
        [else
         (let* ([walked (reverse walked)]
                [still (let take ([w walked] [acc '()])
                         (if (and (pair? w) (= (car (car w)) start)) (take (cdr w) (cons (car w) acc)) (reverse acc)))]
                [after (list-tail walked (length still))])
           (check (pair? still))
           (check (for-all (lambda (w) (>= (cadr w) (- (text-edge v) 0.5))) still))
           (check (>= (length after) 3))
           (check (for-all (lambda (w) (< (- lo 0.5) (cadr w) (+ lo 1.5))) after))
           (check (apply > start (map car after))))]))))

(test "a page opened after such a rewrite shows the view where the page already there does, both ways, with the caret inside the sideways margin or clear of it, and the next rewrites move neither page"
  (for-each
    (lambda (in)
      (let ([v (layout:selected-view)])
        (views:set-point! v (position wide 100 60))
        (settle! v)
        (wheel! v 100 0)
        (wheel-caret-to! v in)
        (rewrite! wide 300)
        (settle! v)
        (let* ([first (offsets v)] [second (open-on v)] [opened (offsets-in second v)])
          (check (and (> (car first) 0) (> (cadr first) 0)))
          (check-equal? first opened)
          (check (near? (caret-at-in page v) (caret-at-in second v)))
          (check (< (abs (- in (car (caret-at-in second v)))) 1))
          (rewrite! wide 300)
          (settle! v)
          (views-test/settled:settle! second (views:id v))
          (rewrite! wide 300)
          (settle! v)
          (views-test/settled:settle! second (views:id v))
          (check-equal? (list first first) (list (offsets v) (offsets-in second v)))
          (test-browser:close! second))))
    '(30 200)))

(test "a cursor put back left of where a hand left the view is brought in by the least move, the sideways margin inside the left edge, and the view is not taken to its start"
  (let ([v (layout:selected-view)])
    (views:set-point! v (position wide 100 60))
    (settle! v)
    (wheel! v 900 0)
    (let ([hand (car (offsets v))] [lo (margin v)])
      (check (< (caret-in v) 0))
      (rewrite! wide 300)
      (settle! v)
      (check (< 0 (car (offsets v)) hand))
      (check (< (- lo 0.5) (caret-in v) (+ lo 1.5))))))

(test "a far move of point made with a rewrite, before the page has told anything of the text as rewritten, is laid at the centre as any far move is, and leaves the view across where the hand left it, the caret inside the sideways margin"
  (let ([v (layout:selected-view)])
    (views:set-point! v (position wide 100 60))
    (settle! v)
    (wheel! v 100 0)
    (wheel-caret-to! v 30)
    (let ([hand (car (offsets v))])
      (check (> hand 0))
      (rewrite! wide 300)
      (views:set-point! v (position wide 190 60))
      (settle! v)
      (check-equal? "center" (view-js v "JSON.parse(view.getAttribute('place')).at"))
      (check-equal? hand (car (offsets v)))
      (check (view-js v "(() => { const c = caretOf(view).getBoundingClientRect(); const r = scrollBox(view).getBoundingClientRect(); return c.top >= r.top && c.bottom <= r.bottom && c.left >= r.left && c.right <= r.right; })()")))))

(test "a command that lays the cursor at an edge of the view leaves the view across where a hand left it, the caret inside the sideways margin, and a page opened then shows the view there too"
  (let ([v (layout:selected-view)])
    (views:set-point! v (position wide 100 60))
    (settle! v)
    (wheel! v 100 0)
    (wheel-caret-to! v 30)
    (let ([hand (car (offsets v))])
      (check (> hand 0))
      (test-browser:press! page "C-l")
      (settle! v)
      (check-equal? hand (car (offsets v)))
      (let ([second (open-on v)])
        (check-equal? (offsets v) (offsets-in second v))
        (check (near? (caret-at-in page v) (caret-at-in second v)))
        (test-browser:close! second)))))

(test "a rewrite that reaches the page before Tuna has the hand's rest moves nothing either, and nothing moves when the rest arrives"
  (let ([v (layout:selected-view)])
    (views:set-point! v (position wide 100 60))
    (settle! v)
    (wheel! v 200 0)
    (evaluate "window.__relay.hold('\"rest\":true')")
    (wheel-caret-to! v 30)
    (let ([hand (offsets v)])
      (check-equal? 1 (evaluate "window.__relay.held.length"))
      (check (< 0 (caret-in v) (margin v)))
      (rewrite! wide 300)
      (settle! v)
      (check-equal? hand (offsets v))
      (evaluate "window.__relay.hold(null)")
      (evaluate "window.__relay.send(0)")
      (settle! v)
      (rewrite! wide 300)
      (settle! v)
      (check-equal? hand (offsets v)))))

(define (press-on-both! v second keys)
  (test-browser:press! page keys)
  (settle! v)
  (views-test/settled:settle! second (views:id v))
  (settle! v))

(define (across-on-both v second) (list (car (offsets v)) (car (offsets-in second v))))

(test "a page opened on a view that following the cursor took sideways, with no hand, goes back to the view's start with the page already there once the start shows the cursor"
  (let* ([followed (make-wide "followed")] [v (show! followed)])
    (views:set-point! v (position followed 100 60))
    (settle! v)
    (test-browser:press! page "C-e")
    (settle! v)
    (let ([taken (car (offsets v))] [second (open-on v)])
      (check (> taken 0))
      (check-equal? taken (car (offsets-in second v)))
      (press-on-both! v second "C-u 4 0 C-b")
      (press-on-both! v second "C-u 2 2 0 C-b")
      (check-equal? '(0 0) (across-on-both v second))
      (test-browser:close! second))))

(test "a page opened on a view that following took left of where a hand left it goes back to the hand's place with the page already there, once that place shows the cursor"
  (let ([v (show! wide)])
    (views:set-point! v (position wide 100 60))
    (settle! v)
    (wheel! v 100 0)
    (wheel-caret-to! v 200)
    (let ([hand (car (offsets v))])
      (check (> hand 100))
      (test-browser:press! page "C-u 5 0 C-b")
      (settle! v)
      (check (< 0 (car (offsets v)) hand))
      (let ([second (open-on v)])
        (check-equal? (car (offsets v)) (car (offsets-in second v)))
        (press-on-both! v second "C-u 1 9 0 C-f")
        (check (> (car (offsets v)) hand))
        (check-equal? (car (offsets v)) (car (offsets-in second v)))
        (press-on-both! v second "C-u 1 4 0 C-b")
        (check-equal? (list hand hand) (across-on-both v second))
        (test-browser:close! second)))))

(define gutted (make-wide "gutted"))

(define (numbers view c start end)
  (and (eq? (views:buffer view) gutted)
       (let ([doc (buffers:document gutted)])
         (let loop ([line (document:line doc start)] [acc '()])
           (if (or (> line (document:line doc end)) (> line (document:line doc (document:length doc))))
               (reverse acc)
               (loop (+ line 1) (cons (list (document:line-start doc line) "123456") acc)))))))

(tables:set! views:gutter-sources numbers (views:gutter-column 10 "numbers" 6))

(test "a cursor put back under the gutter of a view a hand left is not in view: the view follows it by the least move, to the sideways margin past the gutter"
  (let ([v (show! gutted)])
    (views:set-point! v (position gutted 100 60))
    (settle! v)
    (let ([edge (text-edge v)] [lo (margin v)])
      (check (> edge 30))
      (wheel! v 200 0)
      (wheel-caret-to! v (/ edge 2))
      (check (< 0 (caret-in v) edge))
      (let ([hand (car (offsets v))])
        (rewrite! gutted 300)
        (settle! v)
        (check (< 0 (car (offsets v)) hand))
        (check (< (- lo 0.5) (caret-in v) (+ lo 1.5)))))))

(define wrapped (buffers:make (buffers:free-name "wrapped") (text 200 300 "ab")))

(test "where lines wrap, a view a hand left with the cursor in it keeps its top through such rewrites, and stays at its start across"
  (let ([v (show! wrapped)])
    (views:set-point! v (position wrapped 100 60))
    (settle! v)
    (wheel! v 0 120)
    (let ([before (offsets v)])
      (check (> (cadr before) 0))
      (rewrite! wrapped 300)
      (settle! v)
      (rewrite! wrapped 300)
      (settle! v)
      (check-equal? before (offsets v))
      (check-equal? 0 (car (offsets v))))))

(test "a hand's rest that scrolled only down leaves the view its offset across too: the cursor moved to a short line's column is then followed by the least move, not by a return to the start"
  (let* ([short (let ([b (buffers:make (buffers:free-name "short") (string-append (make-string 400 #\x) "\n" (text 60 140 "ab")))])
                  (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
                  b)]
         [v (show! short)])
    (views:set-point! v 300)
    (settle! v)
    (check (> (car (offsets v)) 0))
    (wheel! v 0 40)
    (views:set-point! v (position short 2 30))
    (settle! v)
    (let ([lo (margin v)])
      (check (> (car (offsets v)) 0))
      (check (< (- lo 0.5) (caret-in v) (+ lo 1.5))))))

(test "an edit made in another window on the buffer leaves the offset across of a view a hand left"
  (let ([reading (show! wide)])
    (views:set-point! reading (position wide 100 60))
    (settle! reading)
    (test-browser:press! page "C-x 2")
    (test-browser:wait-for-applied page)
    (let ([typing (car (remq reading (layout:views)))])
      (layout:select! reading)
      (settle! reading)
      (wheel! reading 400 0)
      (let ([before (car (offsets reading))])
        (check (> before 0))
        (layout:select! typing)
        (views:set-point! typing (position wide 100 5))
        (test-browser:wait-for-applied page)
        (test-browser:type! page "xyz")
        (settle! reading)
        (check-equal? before (car (offsets reading))))
      (layout:select! typing)
      (test-browser:press! page "C-x 0")
      (test-browser:wait-for-applied page))))

(test "lines appended to the buffer leave the offset across of a view a hand left"
  (let ([v (layout:selected-view)])
    (wheel! v 100 0)
    (let ([before (car (offsets v))])
      (do ([k 0 (+ k 1)]) ((= k 3))
        (buffers:insert! wide (- (document:length (buffers:document wide)) 1) (string-append "more " (make-string 300 #\m) "\n"))
        (settle! v))
      (check-equal? before (car (offsets v))))))
