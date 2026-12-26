#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (options) (design-tokens) (icons) (codicons) (buffers) (document) (views) (layout) (editing) (echo-area)
        (rich-text) (rich-text-test page) (views-test settled) (views-test box))

(define long (string-append "(define (first-line) " (make-string 120 #\a) " end-of-first)"))
(define longer (string-append "  (let () " (make-string 170 #\b) " end-of-third)"))
(define code (string-append long "\n  short\n" longer "\n  last\n"))

(define prose (string-append "Some words that wrap in a view as narrow as a phone's and in one that is not: " (make-string 60 #\w) " and more of them.\n"))

(define (make . blocks) (apply rich-text-test/page:make (buffers:free-name "code") blocks))

(define (code-block language . lines) (rich-text:code-block (list (cons 'language language)) (apply string-append lines)))

(define (view) (layout:selected-view))

(define (evaluate page js) (views-test/settled:evaluate page js))

(define (settle! page) (views-test/settled:settle! page (views:id (view))))

(define (show! page b)
  (layout:switch-to-buffer b)
  (views:set-point! (view) 1)
  (settle! page))

(define (open! width)
  (let ([page (test-browser:open (page-options [width width] [height 700] [color-scheme (color-scheme light)]))])
    (when (= width 390) (test-browser:emulate-touch! page))
    (views-test/box:install! page)
    (evaluate page views-test/settled:install-js)
    page))

;; BLOCK is the first block of code, VIEW the view's element and BOX the
;; box it scrolls in.
(define (js page expression)
  (evaluate page
    (format "(() => { const view = document.getElementById('view-~a'), box = scrollBox(view), blocks = [...document.querySelectorAll('.rich-text-code-block')], block = blocks[0];
              const lines = (e) => [...e.querySelectorAll('.line')], rect = (e) => e.getBoundingClientRect(); return ~a; })()"
      (views:id (view)) expression)))

(define (slid page) (js page "block.scrollLeft"))
(define (slide! page x) (js page (format "(block.scrollLeft = ~a, true)" x)) (settle! page))
(define (view-still? page) (js page "box.scrollLeft === 0 && box.scrollWidth <= box.clientWidth"))

;; Where the caret is painted, or #f; how far that is into the lines; and
;; whether it is in the block.
(define (caret page) (let ([id (views:id (view))]) (test-browser:call (lambda () (views-test/box:caret page id)))))
(define (caret-in-code page) (- (rectangle-x (caret page)) (js page "rect(lines(block)[0]).left")))
(define (caret-in-block? page)
  (let ([c (caret page)] [r (js page "[rect(block).left, rect(block).right]")])
    (and c (<= (vector-ref r 0) (rectangle-x c)) (<= (+ (rectangle-x c) (rectangle-width c)) (vector-ref r 1)))))

(define (point-at! page text)
  (let ([doc (buffers:document (views:buffer (view)))] [n (string-length text)])
    (let loop ([p 0])
      (if (equal? text (buffers:text-between doc p (+ p n))) (views:set-point! (view) p) (loop (+ p 1)))))
  (settle! page))

(define (press! page keys) (test-browser:press! page keys) (settle! page))

(define (column) (let ([p (views:point (view))] [doc (buffers:document (views:buffer (view)))]) (- p (document:line-start doc (document:line doc p)))))
(define (line-text)
  (let* ([doc (buffers:document (views:buffer (view)))] [l (document:line doc (views:point (view)))])
    (buffers:text-between doc (document:line-start doc l) (- (document:line-start doc (+ l 1)) 1))))

(define (block-middle page) (let ([r (js page "[rect(block).left + rect(block).width / 2, rect(block).top + rect(block).height / 2]")]) (make-point (vector-ref r 0) (vector-ref r 1))))

(define (swipe! page dx dy)
  (let ([from (block-middle page)])
    (test-browser:touch-down! page 1 from)
    (do ([k 1 (+ k 1)]) ((> k 10))
      (test-browser:touch-move! page 1 (make-point (+ (point-x from) (* dx (/ k 10))) (+ (point-y from) (* dy (/ k 10)))))
      (evaluate page "new Promise((done) => requestAnimationFrame(() => done(true)))"))
    (test-browser:touch-up! page 1)
    (settle! page)))

(define (wheel! page dx dy)
  (let ([at (block-middle page)]) (test-browser:call (lambda () (page-wheel! page at dx dy))))
  (settle! page))

;; A finger moves the other way than what a wheel shows. The browser may
;; scroll a few frames after the input, so what comes of it is waited for.
(define (hand! page width dx dy) (if (= width 390) (swipe! page (- dx) (- dy)) (wheel! page dx dy)))

(define (comes! page expression) (test-runner:wait-until (lambda () (settle! page) (js page expression)) (lambda () (js page "[block.scrollLeft, box.scrollTop]"))))

(define (hand-tests width)
  (define page (open! width))
  (define (name text) (format "at ~a px ~a" width text))
  (for-each
    (lambda (wrap?)
      (define b (make (rich-text:paragraph '() "Before it.\n") (code-block "scheme" code) (rich-text:paragraph '() (if wrap? prose "After it.\n"))))
      (buffers:with-buffer b (options:set-local! views:wrap-lines wrap?))
      (test (name (format "a block's lines keep their length and the block scrolls by hand in its own box, in a view that ~a" (if wrap? "wraps" "does not wrap")))
        (show! page b)
        (check-equal? '#(#t #t #t #t)
          (js page "[lines(block).every((l) => Math.abs(rect(l).height - rect(lines(block)[1]).height) < 1), block.scrollWidth > block.clientWidth,
                     rect(block).right <= rect(view.children[1]).right + 0.5, rect(lines(block)[2]).right > rect(block).right]"))
        (check (view-still? page))
        (hand! page width 150 0)
        (comes! page "block.scrollLeft > 0")
        (check (view-still? page))
        (do ([i 0 (+ i 1)]) ((= i 14)) (hand! page width 180 0))
        (comes! page "block.scrollLeft >= block.scrollWidth - block.clientWidth - 1")
        (hand! page width 180 0)
        (check (view-still? page))))
    '(#t #f))

  (test (name "a scroll down that begins on a block scrolls the view, and the block keeps its place")
    (show! page (make (code-block "scheme" code) (rich-text:paragraph '() (apply string-append (map (lambda (i) (format "line ~a\n" i)) (iota 200))))))
    (slide! page 60)
    (hand! page width 0 100)
    (comes! page "box.scrollTop > 40")
    (check-equal? 60 (slid page)))
  page)

(define (cursor-tests page width)
  (define (name text) (format "at ~a px ~a" width text))
  (test (name "the cursor moved out of sight in a line is brought into sight in the block, and one scrolled away is painted nowhere")
    (show! page (make (rich-text:paragraph '() "Before it.\n") (code-block "scheme" code)))
    (point-at! page "(define")
    (check-equal? 0 (slid page))
    (press! page "C-e")
    (check (< 100 (slid page)))
    (check (caret-in-block? page))
    ;; Not under what stands in the corner.
    (check (< (rectangle-x (caret page)) (js page "rect(block.querySelector('.rich-text-copy')).left")))
    (check (view-still? page))
    (press! page "C-a")
    (check-equal? 0 (slid page))
    (check (caret-in-block? page))
    (slide! page 300)
    (check-equal? 300 (slid page))
    (check-equal? #f (caret page))
    (press! page "C-f")
    (check-equal? 0 (slid page))
    (check (caret-in-block? page)))

  (test (name "up and down go by lines and keep their column, however the block scrolls between")
    (point-at! page "end-of-first")
    (let ([from (caret-in-code page)])
      (press! page "C-n")
      (check-equal? "  short" (line-text))
      (check (caret-in-block? page))
      (press! page "C-n")
      (check-equal? longer (line-text))
      (check-equal? from (caret-in-code page))
      (check (caret-in-block? page))
      (press! page "C-p C-p")
      (check-equal? (list long from) (list (line-text) (caret-in-code page)))))

  (test (name "a region's line ends are painted inside the block")
    (point-at! page "(define")
    (press! page "C-SPC C-n C-n C-e")
    (check (< 100 (slid page)))
    (check-equal? #t
      (js page "[...view.shadowRoot.querySelectorAll('#ends > i:not([hidden])')].every((e) => rect(e).left >= rect(block).left - 0.5 && rect(e).right <= rect(block).right + 0.5)"))
    (press! page "C-a")
    (check-equal? 0 (js page "view.shadowRoot.querySelectorAll('#ends > i:not([hidden])').length - lines(block).slice(0, 2).filter((l) => {
      const range = document.createRange(); range.selectNodeContents(l); return range.getBoundingClientRect().right < rect(block).right; }).length"))
    (press! page "C-g"))

  (test (name "a block keeps its sideways place as text comes into it and as the view is drawn again")
    (let ([b (make (rich-text:paragraph '() "Before it.\n") (code-block "scheme" code))])
      (show! page b)
      (js page "(window.__block = block, true)")
      (slide! page 80)
      (do ([i 0 (+ i 1)]) ((= i 5))
        (buffers:insert! b (- (document:length (buffers:document b)) 2) (format "(more ~a)\n" i))
        (settle! page))
      (check-equal? '#(80 #t #t) (js page "[block.scrollLeft, block === window.__block, block.textContent.includes('(more 4)')]"))
      (views:set-point! (view) 3)
      (settle! page)
      (check-equal? 80 (slid page))
      ;; With the cursor in what the hand scrolled out of sight.
      (point-at! page "(define")
      (check-equal? 0 (slid page))
      (slide! page 80)
      (buffers:insert! b (- (document:length (buffers:document b)) 2) "(one more)\n")
      (settle! page)
      (check-equal? 80 (slid page))))

  (test (name "a tall block keeps its place when its longest line is no longer drawn")
    (show! page (make (code-block "scheme" code (apply string-append (map (lambda (i) (format "line ~a\n" i)) (iota 2000))))))
    (slide! page 200)
    (js page "(box.scrollTop = 12000, true)")
    (settle! page)
    (check (< 0 (js page "+view.children[0].dataset.tunaCount")))
    (check-equal? 200 (slid page)))

  (for-each
    (lambda (wrap?)
      (test (name (format "a line drawn in pieces scrolls to its end in a view that ~a" (if wrap? "wraps" "does not wrap")))
        (let ([b (make (rich-text:paragraph '() "Before it.\n") (code-block "" "first\n" (make-string 6000 #\x) "the end\nlast\n") (rich-text:paragraph '() "After it.\n"))])
          (buffers:with-buffer b (options:set-local! views:wrap-lines wrap?))
          (show! page b)
          (point-at! page "xxx")
          (press! page "C-e")
          (check-equal? 6007 (column))
          (check (caret-in-block? page))
          (check (< 20000 (slid page)))
          (check (view-still? page))
          (press! page "C-n")
          (check-equal? "last" (line-text))
          (check (caret-in-block? page))
          (check-equal? 0 (slid page)))))
    '(#t #f)))

(define (corner page n)
  (vector->list
    (js page (format "(() => { const b = blocks[~a], o = rect(b), i = rect(b.querySelector('.ui-action')), l = rect(lines(b)[0]); return [Math.round(o.right - i.right), Math.round((i.top + i.bottom - l.top - l.bottom) / 2)]; })()" n))))

(define (look-tests page width)
  (define (name text) (format "at ~a px ~a" width text))
  (test (name "the space around the code is the same above, below and at the start, and a block of one line is one line high")
    (show! page (make (code-block "python" "make test\n") (code-block "" "make test\n") (code-block "python" "one\ntwo\nthree\n") (code-block "scheme" code)))
    (check-equal? (make-list 4 '#(#t #t #t))
      (vector->list
        (js page "blocks.map((b) => { const o = rect(b), all = lines(b), a = rect(all[0]), z = rect(all[all.length - 1]), above = a.top - o.top;
                    return [above > 0 && Math.abs(above - (o.bottom - z.bottom)) < 0.5, Math.abs(above - (a.left - o.left)) < 0.5, b.scrollHeight <= b.clientHeight]; })")))
    (check-equal? '#(1 1 3 4) (js page "blocks.map((b) => Math.round((rect(b).height - 2 * (rect(lines(b)[0]).top - rect(b).top)) / rect(lines(b)[0]).height))")))

  (test (name "the copy button stands level with the first line, in the corner, however far the code is scrolled, and the code scrolls clear of it")
    (let ([at (corner page 3)])
      (check-equal? at (corner page 0))
      (check-equal? 0 (cadr at))
      (js page "(blocks[3].scrollLeft = 200, true)")
      (settle! page)
      (check-equal? at (corner page 3))
      (js page "(blocks[3].scrollLeft = 1e6, true)")
      (settle! page)
      (check-equal? at (corner page 3))
      (check-equal? #t
        (js page "(() => { const range = document.createRange(); range.selectNodeContents(lines(blocks[3])[2]); return range.getBoundingClientRect().right <= rect(blocks[3].querySelector('.ui-action')).left + 0.5; })()"))
      (check-equal? #t (js page "getComputedStyle(blocks[3].querySelector('.rich-text-copy')).backgroundColor === getComputedStyle(blocks[3]).backgroundColor"))))

  (test (name (if (= width 390) "the language's name is not shown" "the language's name stands before the button, over the block's background"))
    (check-equal? (if (= width 390) '#("none" "none") '#("block" "none"))
      (js page "blocks.slice(0, 2).map((b) => getComputedStyle(b, '::before').display)"))
    (when (= width 1000)
      (check-equal? #t (js page "getComputedStyle(block, '::before').backgroundColor === getComputedStyle(block).backgroundColor")))))

(for-each
  (lambda (width)
    (let ([page (hand-tests width)])
      (cursor-tests page width)
      (look-tests page width)
      (test-browser:close! page)))
  '(390 1000))

(define wide (open! 1000))

(test "a drag that selects past the block's edge goes on through the line, and the view does not move sideways"
  (show! wide (make (rich-text:paragraph '() "Before it.\n") (code-block "" code)))
  (let ([r (js wide "[rect(lines(block)[2]).left + 100, rect(lines(block)[2]).top + 10, rect(block).right]")])
    (test-browser:call
      (lambda ()
        (define (mouse! type x buttons)
          (cdp-call (page-session wide) "Input.dispatchMouseEvent"
            (list (cons "type" type) (cons "x" x) (cons "y" (vector-ref r 1)) (cons "button" "left") (cons "buttons" buttons) (cons "clickCount" 1))))
        (mouse! "mousePressed" (vector-ref r 0) 1)
        (for-each (lambda (x) (mouse! "mouseMoved" x 1)) (list 400 700 (- (vector-ref r 2) 30) (+ (vector-ref r 2) 5) (+ (vector-ref r 2) 7)))
        (mouse! "mouseReleased" (+ (vector-ref r 2) 7) 0)))
    (settle! wide)
    (check (views:mark (view)))
    (check-equal? longer (line-text))
    (check (< 90 (column)))
    (check (caret-in-block? wide))
    (check (view-still? wide))))
