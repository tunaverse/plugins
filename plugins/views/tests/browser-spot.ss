(import (tuna) (test) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (document) (editing) (options)
        (views-test settled))

(define page (test-browser:open (page-options [width 1000] [height 700])))

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(evaluate views-test/settled:install-js)

(define (id) (views:id (layout:selected-view)))

(define (settle!)
  (test-browser:wait-for-applied page)
  (evaluate (format "window.__settled(~a)" (id))))

(define (show! text wrap?)
  (let ([b (buffers:make (buffers:free-name "spot") text)])
    (buffers:with-buffer b (options:set-local! views:wrap-lines wrap?))
    (layout:switch-to-buffer b)
    (settle!)
    b))

;; The page's own layout says which character lies under a point: the
;; caret the browser puts there, read as the code points before it in its
;; stretch of text. A point on the edge between two lines, where the
;; element under it is not the one the caret is in, is not judged.
(define (caret-at x y)
  (evaluate
    (format (string-append
              "(() => { const c = document.caretPositionFromPoint(~a, ~a); const t = c.offsetNode;"
              " const m = t.parentElement.closest('[data-tuna-at]'); if (!document.elementFromPoint(~a, ~a).closest('[data-tuna-at]').contains(m)) return false; const r = document.createRange(); r.selectNodeContents(m); r.setEnd(t, c.offset);"
              " return [m.getAttribute('data-tuna-at'), [...r.toString()].length]; })()")
            x y x y)))

(define (click-at! x y)
  (test-browser:call (lambda () (cdp-call (page-session page) "Input.dispatchMouseEvent"
                                  (list (cons "type" "mousePressed") (cons "x" x) (cons "y" y) (cons "button" "left") (cons "buttons" 1) (cons "clickCount" 1)))))
  (test-browser:call (lambda () (cdp-call (page-session page) "Input.dispatchMouseEvent"
                                  (list (cons "type" "mouseReleased") (cons "x" x) (cons "y" y) (cons "button" "left") (cons "buttons" 0) (cons "clickCount" 1)))))
  (settle!))

(define (mark-position mark count)
  (+ (string->number (substring mark 1 (string-length mark))) count))

(define (clicks-land text wrap? n)
  (let ([b (show! text wrap?)])
    (let ([box (evaluate (format "(() => { const r = document.getElementById('view-~a').getBoundingClientRect(); return [r.left, r.top, r.width, r.height] })()" (id)))])
      (let loop ([k 0] [seed 7] [ok 0] [bad '()])
        (if (= k n)
            (list ok (reverse bad))
            (let* ([x (+ (vector-ref box 0) 20 (mod (* seed 37) (exact (floor (- (vector-ref box 2) 60)))))]
                   [y (+ (vector-ref box 1) 10 (mod (* seed 53) (exact (floor (- (vector-ref box 3) 40)))))]
                   [caret (caret-at x y)])
              (if (not caret)
                  (loop k (mod (+ (* seed 31) 11) 9973) ok bad)
              (begin
              (click-at! x y)
              (let ([want (mark-position (vector-ref caret 0) (vector-ref caret 1))] [got (views:point (layout:selected-view))])
                (if (= want got)
                    (loop (+ k 1) (mod (+ (* seed 31) 11) 9973) (+ ok 1) bad)
                    (loop (+ k 1) (mod (+ (* seed 31) 11) 9973) ok (cons (list x y want got) bad))))))))))))

(define prose
  (apply string-append (map (lambda (i) (format "Paragraph ~a: the quick brown fox jumps over the lazy dog, again and again, until the line wraps more than once in this view.\n" i)) (iota 40))))

(test "fifty clicks in ordinary text land where the page's caret is"
  (check-equal? '(50 ()) (clicks-land (apply string-append (map (lambda (i) (format "line ~a of short text\n" i)) (iota 200))) #f 50)))

(test "fifty clicks in wrapped prose land where the page's caret is"
  (check-equal? '(50 ()) (clicks-land prose #t 50)))

(test "M-r moves point to the middle line, then the top and the bottom"
  (let ([b (show! (apply string-append (map (lambda (i) (format "line ~a\n" i)) (iota 300))) #f)])
    (test-browser:press! page "M-r")
    (settle!)
    (let ([middle (document:line (buffers:document b) (views:point (layout:selected-view)))])
      (test-browser:press! page "M-r")
      (settle!)
      (let ([top (document:line (buffers:document b) (views:point (layout:selected-view)))])
        (test-browser:press! page "M-r")
        (settle!)
        (let ([bottom (document:line (buffers:document b) (views:point (layout:selected-view)))])
          (check-equal? 1 top)
          (check (< top middle bottom)))))))
