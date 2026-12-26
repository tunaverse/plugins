#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (buffers) (document) (views) (layout) (rich-text) (rich-text-test page))

(define page (test-browser:open (page-options [width 390] [height 700])))

(define (cell attributes text) (rich-text:table-cell attributes (string-append text "\n")))

(define (row . cells) (apply rich-text:table-row '() cells))

(define header '((header . #t)))

(define (places table)
  (layout:switch-to-buffer (rich-text-test/page:make (buffers:free-name "table") table))
  (test-browser:wait-for-applied page)
  (let* ([answer (test-browser:call
                   (lambda ()
                     (cdp-call (page-session page) "Runtime.evaluate"
                       (list (cons "returnByValue" #t)
                             (cons "expression"
                               (string-append
                                 "(() => { const boxes = [...document.querySelectorAll('.rich-text-table-cell')].map(c => c.getBoundingClientRect());"
                                 " const rank = (side, box) => [...new Set(boxes.map(b => Math.round(b[side])))].sort((a, b) => a - b).indexOf(Math.round(box[side]));"
                                 " return boxes.map(b => [rank('left', b), rank('right', b), rank('top', b)]); })()"))))))])
    (map vector->list (vector->list (cdr (assoc "value" (cdr (assoc "result" answer))))))))

(test "a cell over two columns lies over both, and the next stands in the third"
  (check-equal? '((0 0 0) (1 1 0) (2 2 0) (0 1 1) (2 2 1))
                (places (rich-text:table '((columns . 3))
                          (row (cell header "item") (cell header "count") (cell header "price"))
                          (row (cell '((colspan . 2)) "total") (cell '() "9.50"))))))

(test "a row that ends early leaves the rest of its columns empty"
  (check-equal? '((0 0 0) (0 0 1) (1 1 1) (0 0 2) (1 1 2))
                (places (rich-text:table '((columns . 2)) (row (cell '() "short")) (row (cell '() "a") (cell '() "b")) (row (cell '() "c") (cell '() "d"))))))

(test "a cell wider than its table stays in its row, and the rows after it in theirs"
  (check-equal? '(0 0 1 2)
                (map caddr (places (rich-text:table '((columns . 1)) (row (cell '() "a") (cell '() "b")) (row (cell '((colspan . 1000)) "c")) (row (cell '() "d")))))))

(define (evaluate js)
  (cdr (assoc "value" (cdr (assoc "result"
    (test-browser:call (lambda () (cdp-call (page-session page) "Runtime.evaluate" (list (cons "returnByValue" #t) (cons "expression" js)))))))))) 

(test "a table breaks no word and scrolls in its own box when its words do not fit the view; one that fits has no more room than it needs"
  (let ([wide (map (lambda (w) (cell '() w)) '("extraordinary" "consideration" "international" "configuration" "documentation"))])
    (places (rich-text:table '((columns . 5)) (apply row wide)))
    (check-equal? '#(#t #t #t)
      (evaluate "(() => { const t = document.querySelector('.rich-text-table'); const heights = [...t.querySelectorAll('.line')].map((l) => l.getClientRects().length);
                          return [t.scrollWidth > t.clientWidth, t.getBoundingClientRect().right <= t.closest('.view-lines').getBoundingClientRect().right + 0.5, heights.every((n) => n === 1)]; })()")))
  (places (rich-text:table '((columns . 2)) (row (cell '() "a") (cell '() "b"))))
  (check-equal? #t (evaluate "(() => { const t = document.querySelector('.rich-text-table'); return t.scrollWidth === t.clientWidth && t.clientWidth < 100; })()")))

(test "a cursor in a cell that a wide table hides is brought into sight in the table's own box, which leaves the view where it is"
  (let ([words '("extraordinary" "consideration" "international" "configuration" "documentation")])
    (define (look) (evaluate "(() => { const t = document.querySelector('.rich-text-table'), view = t.closest('.view'), c = view.shadowRoot.querySelector('#carets > [part~=\"primary\"]:not([hidden])')?.getBoundingClientRect(), r = t.getBoundingClientRect();
                                        return [t.scrollLeft > 0, view.shadowRoot.getElementById('scroller').scrollLeft, c !== undefined && c.left >= r.left && c.right <= r.right]; })()"))
    (places (rich-text:table '((columns . 5)) (apply row (map (lambda (w) (cell '() w)) words))))
    (let* ([doc (buffers:document (views:buffer (layout:selected-view)))] [end (- (document:length doc) 5)])
      (views:set-point! (layout:selected-view) end)
      (test-browser:wait-for-applied page)
      (test-runner:wait-until (lambda () (equal? '#(#t 0 #t) (look))) look))))
