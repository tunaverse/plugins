#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (views-test settled)
        (views-test box))

(define wide (test-browser:open (page-options [width 1200] [height 800])))

(views-test/box:install! wide)

(define narrow (test-browser:open (page-options [width 700] [height 500])))

(views-test/box:install! narrow)

(define b (buffers:make (buffers:free-name "shared") (apply string-append (map (lambda (i) (format "row ~a\n" (+ i 1))) (iota 2000)))))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (evaluate page js) (views-test/settled:evaluate page js))

(for-each (lambda (page) (evaluate page views-test/settled:install-js)) (list wide narrow))

(define (settle-both!)
  (views-test/settled:settle! wide (views:id v))
  (views-test/settled:settle! narrow (views:id v))
  (views-test/settled:settle! wide (views:id v)))

(define (scroller) (format "scrollBox(document.getElementById('view-~a'))" (views:id v)))

(define (scroll-top page) (evaluate page (format "~a.scrollTop" (scroller))))

;; The number of the row at the box's top edge, and how far into the
;; row the edge lies, to a tenth of the row.
(define (top-row page)
  (evaluate page
    (format (string-append "(() => { const s = ~a; const top = s.getBoundingClientRect().top + s.clientTop;"
                           " for (const row of document.querySelectorAll('#view-~a > .view-lines > [data-tuna-row]')) {"
                           "   const r = row.getBoundingClientRect();"
                           "   if (r.bottom > top + 0.5) return [Number(row.dataset.tunaRow), Math.round(10 * (top - r.top) / r.height)]; }"
                           " return null; })()")
            (scroller) (views:id v))))

(define (wheel! page turn)
  (let ([at (evaluate page (format "(() => { const r = ~a.getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; })()" (scroller)))])
    (test-browser:call
      (lambda ()
        (cdp-call (page-session page) "Input.dispatchMouseEvent"
          (list (cons "type" "mouseWheel") (cons "x" (inexact (vector-ref at 0))) (cons "y" (inexact (vector-ref at 1)))
                (cons "deltaX" 0) (cons "deltaY" turn)))))))

(define (reports page) (evaluate page (format "window.__reportsSent(~a)" (views:id v))))

(define (frames! page n)
  (evaluate page (format "(async () => { for (let i = 0; i < ~a; i++) await new Promise((done) => requestAnimationFrame(done)); return true; })()" n)))

(define (rest-on! page other turn)
  (let ([before (top-row other)])
    (wheel! page turn)
    (test-runner:wait-until (lambda () (not (equal? before (top-row other)))))
    (settle-both!)))

(settle-both!)

(test "two pages of unequal size show one view: where a hand rests it in one, the other lays the same row at its top edge, the first is not moved by the place it made, and once both are settled neither tells anything more"
  (rest-on! wide narrow 3000)
  (let ([offset (scroll-top wide)] [row (top-row wide)])
    (check (> (vector-ref row 0) 100))
    (check-equal? row (top-row narrow))
    (rest-on! narrow wide 2000)
    (check (> (scroll-top wide) offset))
    (check-equal? (top-row narrow) (top-row wide))
    (let ([told (list (reports wide) (reports narrow))] [at (list (scroll-top wide) (scroll-top narrow))])
      (frames! wide 10)
      (frames! narrow 10)
      (check-equal? told (list (reports wide) (reports narrow)))
      (check-equal? at (list (scroll-top wide) (scroll-top narrow))))))
