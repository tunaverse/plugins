#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (layout) (layout-split) (buffers) (document) (options)
        (views-test md) (views-test settled) (views-test box))

(define (open-page height)
  (let ([page (test-browser:open (page-options [width 1000] [height height]))])
    (views-test/box:install! page)
    (evaluate page views-test/settled:install-js)
    page))

(define (evaluate page js) (views-test/settled:evaluate page js))

(define page (open-page 800))

(define other (open-page 500))

(define (settle! view)
  (views-test/settled:settle! page (views:id view))
  (views-test/settled:settle! other (views:id view))
  (views-test/settled:settle! page (views:id view)))

(define (scroller view) (format "scrollBox(document.getElementById('view-~a'))" (views:id view)))

;; The text of the row at the box's top edge and how much of the row is
;; above the edge, in px.
(define (top-on page view)
  (evaluate page
    (format (string-append "(() => { const s = ~a; const top = s.getBoundingClientRect().top + s.clientTop;"
                           " for (const row of document.querySelectorAll('#view-~a > .view-lines [data-tuna-row]')) {"
                           "   const r = row.getBoundingClientRect();"
                           "   if (r.bottom > top + 0.5) return row.textContent.slice(0, 9).trim() + ' ' + Math.round(top - r.top); }"
                           " return null; })()")
            (scroller view) (views:id view))))

(define (across-on page view) (evaluate page (format "Math.round(~a.scrollLeft)" (scroller view))))

;; What the two pages and one opened only then show, as READ reads it.
(define (on-pages read view)
  (settle! view)
  (let ([new (open-page 650)])
    (views-test/settled:settle! new (views:id view))
    (let ([all (list (read page view) (read other view) (read new view))])
      (test-browser:close! new)
      all)))

(define (tops view) (on-pages top-on view))

(define (wheel! view dx dy)
  (let ([box (test-browser:call (lambda () (element-box (car (page-query page (format "#view-~a" (views:id view)))))))])
    (test-browser:call
      (lambda () (page-wheel! page (make-point (+ (rectangle-x box) 200) (+ (rectangle-y box) 100)) dx dy)))))

;; A hand's rest is the view's place once the other page is laid there.
(define (rest-at! view dy there?)
  (wheel! view 0 dy)
  (test-runner:wait-until
    (lambda () (settle! view) (let ([top (top-on page view)]) (and (there? top) (equal? top (top-on other view)))))
    (lambda () (list (top-on page view) (top-on other view)))))

(define (rest-inside! view)
  (rest-at! view 333 (lambda (top) (not (equal? top "row 1 0")))))

(define (names word from to) (map (lambda (i) (format "~a ~a\n" word (+ from i))) (iota (- (+ to 1) from))))

(define (rows names) (map (lambda (n) (views-test/md:para '() n)) names))

(define (rows-buffer names) (buffers:make (buffers:free-name "rows") (apply views-test/md:doc '() (rows names))))

(define (text-buffer names) (buffers:make (buffers:free-name "text") (apply string-append names)))

(define (put-rows! b at names) (for-each (lambda (row) (buffers:insert! b at row)) (reverse (rows names))))

(define (put-text! b at names) (buffers:insert! b at (apply string-append names)))

(define (end-of b) (- (document:length (buffers:document b)) 1))

(define v (layout:selected-view))

(define (show! b)
  (layout:switch-to-buffer b)
  (settle! v)
  b)

(for-each
  (lambda (what make put! rests)
    (test (string-append "at its top, a view stays there when " what " come in above, on the pages open and on a new one")
      (let ([b (show! (make (names "row" 1 100)))])
        (put! b 1 (names "new" 1 2))
        (check-equal? '("new 1 0" "new 1 0" "new 1 0") (tops v))
        (rest-at! v 333 (lambda (top) (not (equal? top "new 1 0"))))
        (rest-at! v -5000 (lambda (top) (equal? top "new 1 0")))
        (put! b 1 (names "newer" 1 2))
        (check-equal? '("newer 1 0" "newer 1 0" "newer 1 0") (tops v))
        (rest-at! v 333 (lambda (top) (not (equal? top "newer 1 0"))))
        (rest-at! v -5000 (lambda (top) (equal? top "newer 1 0")))
        (views:set-point! v 30)
        (settle! v)
        (put! b 1 (names "newest" 1 2))
        (check-equal? '("newest 1 0" "newest 1 0" "newest 1 0") (tops v))))
    (test (string-append "past its top, a view holds its row when " what " come in above, on the pages open and on a new one")
      (for-each
        (lambda (dy)
          (let ([b (show! (make (names "row" 1 100)))])
            (rest-at! v dy (lambda (top) (not (equal? top "row 1 0"))))
            (let ([before (top-on page v)])
              (put! b 1 (names "new" 1 2))
              (check-equal? (list before before before) (tops v)))))
        rests)))
  '("rows" "lines of text")
  (list rows-buffer text-buffer)
  (list put-rows! put-text!)
  '((9 333) (333)))

;; Each line wraps to several rows of text, so the text is longer than
;; the page though it has fewer lines than the page has room for.
(define (long-lines from to)
  (map (lambda (n) (string-append (substring n 0 (- (string-length n) 1)) (apply string-append (map (lambda (i) " words") (iota 120))) "\n"))
       (names "line" from to)))

(define (start-of b line) (document:line-start (buffers:document b) line))

(define (cut-by top) (let loop ([i (- (string-length top) 1)]) (if (char=? #\space (string-ref top i)) (substring top (+ i 1) (string-length top)) (loop (- i 1)))))

;; Scrolled into a line, whose number it returns.
(define (into-a-line! b)
  (rest-at! v 1150 (lambda (top) (not (member (cut-by top) '("0")))))
  (let ([top (top-on page v)])
    (find (lambda (n) (let ([name (format "line ~a w" n)]) (and (<= (string-length name) (string-length top)) (string=? name (substring top 0 (string-length name))))))
          (iota 100))))

(define (on-a-new-page read) (caddr (on-pages read v)))

(define (at-end page view)
  (evaluate page (format "(() => { const s = ~a; return s.scrollTop >= s.scrollHeight - s.clientHeight - 1; })()" (scroller view))))

(test "a view scrolled into a wrapped line keeps that line and its cut on a new page when the line above it is deleted, and shows the joined line when it is joined to it"
  (let* ([b (show! (text-buffer (long-lines 1 25)))] [n (into-a-line! b)] [before (top-on page v)])
    (buffers:replace! b (start-of b (- n 1)) (start-of b n) "")
    (check-equal? before (on-a-new-page top-on))
    (buffers:replace! b (- (start-of b (- n 1)) 1) (start-of b (- n 1)) "")
    (let ([joined (format "line ~a w" (- n 2))])
      (check-equal? joined (substring (on-a-new-page top-on) 0 (string-length joined))))))

(test "a view scrolled into a wrapped row of a tree that is deleted shows the next row on a new page, cut by as much"
  (let* ([b (show! (rows-buffer (long-lines 1 25)))] [n (into-a-line! b)] [cut (cut-by (top-on page v))]
         [row (document:enclosing (buffers:document b) (+ (start-of b n) 4))])
    (buffers:replace! b (document:node-start row) (document:node-end row) "")
    (check-equal? (string-append (substring (format "line ~a words" (+ n 1)) 0 9) " " cut) (on-a-new-page top-on))))

(test "a view scrolled into a long wrapped text rewritten shorter, still longer than the page, is at its end on a new page"
  (let ([b (show! (text-buffer (long-lines 1 30)))])
    (rest-at! v 2300 (lambda (top) (not (equal? top "line 1 w 0"))))
    (buffers:replace! b 1 (end-of b) (apply string-append (long-lines 1 12)))
    (check (on-a-new-page at-end))))

(test "a second view of the buffer, scrolled elsewhere, holds its row when rows come in above both"
  (let* ([b (show! (rows-buffer (names "row" 1 100)))] [second (layout-split:split-view! v (layout-split:direction column))])
    (settle! second)
    (rest-inside! second)
    (let ([before (top-on page second)])
      (put-rows! b 1 (names "new" 1 2))
      (check-equal? '("new 1 0" "new 1 0" "new 1 0") (tops v))
      (check-equal? (list before before before) (tops second)))
    (layout:select! second)
    (layout:delete-view)
    (layout:select! v)))

(test "a view that tails stays at its end when rows come in above and below"
  (let ([b (rows-buffer (names "row" 1 100))])
    (buffers:with-buffer b (options:set-local! views:tail #t))
    (show! b)
    (wheel! v 0 100000)
    (test-runner:wait-until (lambda () (settle! v) (at-end page v)))
    (put-rows! b 1 (names "new" 1 2))
    (put-rows! b (end-of b) (names "last" 1 2))
    (settle! v)
    (check (at-end page v))))

(test "at its top and scrolled sideways, a view keeps its column when rows come in above"
  (let ([b (rows-buffer (map (lambda (i) (string-append (format "row ~a " (+ i 1)) (make-string 400 #\x) "\n")) (iota 100)))])
    (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
    (show! b)
    (wheel! v 300 0)
    (test-runner:wait-until (lambda () (settle! v) (and (> (across-on page v) 0) (= (across-on page v) (across-on other v)))))
    (let ([across (across-on page v)])
      (put-rows! b 1 (list "new 1\n" "new 2\n"))
      (check-equal? (list across across across) (on-pages across-on v))
      (check-equal? '("new 1 0" "new 1 0" "new 1 0") (tops v)))))
