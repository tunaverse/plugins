(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (layout) (layout-split) (buffers) (document)
        (editing) (options) (views-test settled) (views-test box) (views-test reader) (views-test carets) (views-test prose)
        (views-test one-line))

(define page (test-browser:open (page-options [width 1000] [height 700]) views-test/reader:script))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define (settle! v) (views-test/settled:settle! page (views:id v)))

(define (painted v)
  (let ([id (views:id v)])
    (length (test-browser:call (lambda () (views-test/box:carets page id))))))

(define (named v)
  (evaluate (format "JSON.parse(document.getElementById('view-~a').getAttribute('carets') ?? '[]').map((c) => c[0])" (views:id v))))

(define (untrue v) (views-test/carets:untrue page v (views-test/reader:plain (views:buffer v))))

(define (show! b)
  (layout:switch-to-buffer b)
  (let ([v (layout:selected-view)])
    (test-browser:wait-for-applied page)
    (settle! v)
    v))

(define (wheel! v dx dy)
  (let* ([selector (format "#view-~a" (views:id v))]
         [box (test-browser:call (lambda () (element-box (car (page-query page selector)))))])
    (test-browser:call
      (lambda () (page-wheel! page (make-point (+ (rectangle-x box) 200) (+ (rectangle-y box) 100)) dx dy)))
    (settle! v)))

;; The position that stands at the left edge of the view's first row, as
;; the reader finds it.
(define (rows v)
  (evaluate (views-test/reader:call "rows" (views:id v) (views-test/reader:plain (views:buffer v)))))

(options:set! views:hand-scroll-moves-point #f)

(test "where lines do not wrap, a cursor in a part of a long line the page does not hold is named to the page by no caret and the page paints none; a key that moves it brings the view to it, and its caret is painted where it stands"
  (let ([b (buffers:make (buffers:free-name "one line") (string-append (views-test/one-line:text 750000) "\n"))])
    (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
    (let ([v (show! b)])
      (views:set-point! v 40001)
      (test-browser:wait-for-applied page)
      (settle! v)
      (check-equal? '(#(40001) 1 ()) (list (named v) (painted v) (untrue v)))
      (wheel! v -400000 0)
      (check-equal? 0 (evaluate (format "scrollBox(document.getElementById('view-~a')).scrollLeft" (views:id v))))
      (check-equal? '(#() 0 ()) (list (named v) (painted v) (untrue v)))
      (test-browser:press! page "C-f")
      (settle! v)
      (check-equal? '(#(40002) 1 ()) (list (named v) (painted v) (untrue v))))
    (buffers:kill! b)))

(define prose (buffers:make (buffers:free-name "prose") (views-test/prose:text 400)))

(define (line-start n) (document:line-start (buffers:document prose) n))

(test "cursors in rows the page holds only a stand-in for, above and below what it shows, have no caret, and the cursor in its rows has its own"
  (let ([v (show! prose)])
    (views:set-point! v (+ (line-start 200) 7))
    (test-browser:wait-for-applied page)
    (settle! v)
    (let ([above (views:add-cursor! v (+ (line-start 2) 3))] [below (views:add-cursor! v (+ (line-start 398) 3))])
      (test-browser:wait-for-applied page)
      (settle! v)
      (check-equal? (list (vector (+ (line-start 200) 7)) 1 '()) (list (named v) (painted v) (untrue v)))
      (views:remove-cursor! v above)
      (views:remove-cursor! v below))))

(test "a fold made over the cursor opens, and the caret stands at the cursor; a cursor at either edge of a fold has its caret at that edge of the fold's mark"
  (let ([v (show! prose)] [p (+ (line-start 12) 4)])
    (views:set-point! v p)
    (views:fold! v (line-start 11) (line-start 14))
    (test-browser:wait-for-applied page)
    (settle! v)
    (check-equal? (list '() 1 '()) (list (views:folds-at v p) (painted v) (untrue v)))
    (let ([start (+ (line-start 20) 6)] [end (+ (line-start 22) 9)])
      (views:fold! v start end)
      (let ([edges (lambda ()
                     (let ([c (let ([id (views:id v)]) (test-browser:call (lambda () (views-test/box:caret page id))))]
                           [f (evaluate (format "(() => { const r = document.querySelector('#view-~a .fold').getBoundingClientRect(); return [r.left, r.right, r.top, r.bottom]; })()"
                                                (views:id v)))])
                       (and c
                            (< (vector-ref f 2) (+ (rectangle-y c) (/ (rectangle-height c) 2)) (vector-ref f 3))
                            (list (< (abs (- (rectangle-x c) (vector-ref f 0))) 2.5) (< (abs (- (rectangle-x c) (vector-ref f 1))) 2.5)))))])
        (views:set-point! v start)
        (test-browser:wait-for-applied page)
        (settle! v)
        (check-equal? '(1 (#t #f)) (list (painted v) (edges)))
        (views:set-point! v end)
        (test-browser:wait-for-applied page)
        (settle! v)
        (check-equal? '(1 (#f #t)) (list (painted v) (edges))))
      (views:unfold! v start))))

(test "a cursor at the buffer's very end, on its empty last line, has its caret at that line's start"
  (let ([v (show! prose)])
    (test-browser:press! page "M->")
    (settle! v)
    (check-equal? (- (document:length (buffers:document prose)) 1) (views:point v))
    (check-equal? '(1 ()) (list (painted v) (untrue v)))
    (let ([last (vector-ref (rows v) (- (vector-length (rows v)) 1))])
      (check-equal? (vector (views:point v) (views:point v)) last))))

(test "two views of one buffer, one that wraps its lines and one that does not, each paint the caret of their own cursor where their own layout puts it"
  (let ([wrapping (show! prose)])
    (test-browser:press! page "C-x 3")
    (let ([plain (car (remq wrapping (layout:views)))])
      (views:set-option! plain views:wrap-lines #f)
      (views:set-point! wrapping (+ (line-start 9) 130))
      (views:set-point! plain (+ (line-start 16) 11))
      (test-browser:wait-for-applied page)
      (settle! wrapping)
      (settle! plain)
      (check-equal? '(1 () 1 ()) (list (painted wrapping) (untrue wrapping) (painted plain) (untrue plain)))
      (check (evaluate (format "document.getElementById('view-~a').classList.contains('nowrap') && !document.getElementById('view-~a').classList.contains('nowrap')"
                               (views:id plain) (views:id wrapping))))
      (layout:select! wrapping)
      (test-browser:press! page "C-x 1"))))

(buffers:define-kind carets-page (content nodes))
(buffers:define-kind carets-para)
(buffers:define-kind carets-word (inline))

;; Where each "three" starts in B.
(define (threes b)
  (let ([doc (buffers:document b)])
    (filter (lambda (p) (equal? "three" (buffers:text-between doc p (+ p 5))))
            (iota (- (document:length doc) 5)))))

(test "where two nodes in a line meet, with or without a node of no text between them, the caret stands at the one point all their edges share, and Down lands on the stop there, which only the server can tell from the other positions at that point"
  (let* ([b (buffers:make (buffers:free-name "nodes")
              (carets-page '()
                (carets-para '() "one " (carets-word '() "two") (carets-word '() "three") " four\n")
                (carets-para '() "one " (carets-word '() "two") (carets-word '() "three") " four\n")
                (carets-para '() "one " (carets-word '() "two") (carets-word '() "") (carets-word '() "three") " four\n")))]
         [v (show! b)] [met (threes b)]
         [true? (lambda () (list (painted v) (views-test/carets:untrue page v (views-test/reader:runs b))))]
         [down (lambda ()
                 (let ([reports (test-runner:reports-during (lambda () (test-browser:press! page "<down>") (settle! v)))])
                   (list (map condition-message reports) (views:point v))))])
    (check-equal? met (map (lambda (p) (buffers:stop b (- p 2))) met))
    (views:set-point! v (car met))
    (test-browser:wait-for-applied page)
    (settle! v)
    (check-equal? '(1 ()) (true?))
    (check-equal? (list '() (cadr met)) (down))
    (check-equal? '(1 ()) (true?))
    (check-equal? (list '() (caddr met)) (down))
    (check-equal? '(1 ()) (true?))
    (buffers:kill! b)))

;; The reader of rows, given text of the test's own making as a view's
;; rows are marked: the places it finds for positions, each as the left
;; edge found, or null where it finds none.
(define (places html positions)
  (evaluate
    (format (string-append
              "(async () => { const { read } = await import('views-rows');"
              " const box = document.createElement('div'); box.style.cssText = 'position: fixed; left: 0; top: 0; font: 16px monospace; white-space: pre';"
              " box.innerHTML = ~s; document.body.append(box);"
              " const left = box.getBoundingClientRect().left;"
              " const reader = read([...box.children], left, () => false);"
              " const found = ~a.map((p) => { const c = reader.caret(p, 1); return c === null ? null : Math.round(c.x); });"
              " box.remove(); return found; })()")
            html (format "[~a]" (apply string-append (map (lambda (p) (format "~a," p)) positions))))))

(test "the reader of rows lays a position that no text starts or ends at where the text after it starts, but not where a stand-in for text the page does not hold lies between what is laid before the position and after it"
  (let* ([row (lambda (between)
                (string-append "<div data-tuna-at=\"t1\"><span data-tuna-at=\"t1\">abcd</span>" between
                               "<span data-tuna-at=\"t9\">ijkl</span></div>"))]
         [whole (places (row "<span data-tuna-count=\"0\"></span>") '(1 5 7 9 13))]
         [cut (places (row "<span data-tuna-count=\"2\"></span>") '(1 5 7 9 13))])
    (check-equal? (vector-ref whole 3) (vector-ref whole 2))
    (check (number? (vector-ref whole 2)))
    (check-equal? (list (vector-ref whole 0) (vector-ref whole 1) 'null (vector-ref whole 3) (vector-ref whole 4))
                  (vector->list cut))))
