(import (tuna) (test) (test-browser) (cdp) (cdp page) (views) (layout) (layout-split) (buffers) (editing) (tables)
        (views-test settled))

(define page (test-browser:open (page-options [width 1200] [height 900])))

(define (call method . params)
  (test-browser:call (lambda () (cdp-call (page-session page) method (if (null? params) '() (car params))))))

(define (evaluate js)
  (cdr (assoc "value" (cdr (assoc "result" (call "Runtime.evaluate" (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t))))))))

(evaluate views-test/settled:install-js)

(define (lines name) (buffers:make (buffers:free-name name) (apply string-append (map (lambda (i) (format "~a ~a\n" name (+ i 1))) (iota 500)))))

(define (settle-all!)
  (test-browser:wait-for-applied page)
  (for-each (lambda (v) (evaluate (format "window.__settled(~a)" (views:id v)))) (layout:views)))

;; A hand's scroll at rest, so no view follows the cursor through the
;; layout's changes and each keeps the offset the hand left.
(define (scroll-by-hand! v px)
  (evaluate
    (format (string-append
              "(async () => { const v = document.getElementById('view-~a');"
              " v.shadowRoot.getElementById('scroller').dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, pointerType: 'mouse' }));"
              " v.shadowRoot.getElementById('scroller').scrollTop += ~a;"
              " for (let i = 0; i < 3; i++) await new Promise((done) => requestAnimationFrame(done));"
              " window.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, pointerType: 'mouse' }));"
              " return true; })()")
            (views:id v) px))
  (settle-all!))

;; Each view's element is marked as the node it is, with its offset and
;; the number of the place it was last laid at.
(define (mark-views!)
  (evaluate
    (string-append
      "(() => { window.__views = {};"
      " for (const v of document.querySelectorAll('.view[id]')) {"
      "   v.__node = v.id;"
      "   window.__views[v.id] = [v.shadowRoot.getElementById('scroller').scrollTop, JSON.parse(v.getAttribute('place')).n]; }"
      " return true; })()")))

(define (kept)
  (map (lambda (entry) (cons (vector-ref entry 0) (vector-ref entry 1)))
       (vector->list
         (evaluate
           (string-append
             "(() => Object.entries(window.__views).flatMap(([id, [top, n]]) => {"
             " const v = document.getElementById(id); if (v === null) return [];"
             " return [[id, v.__node === id && v.shadowRoot.getElementById('scroller').scrollTop === top && JSON.parse(v.getAttribute('place')).n === n]]; }))()")))))

(define (facts-told? v)
  (let ([before (evaluate (format "window.__reportsSent(~a)" (views:id v)))])
    (scroll-by-hand! v 40)
    (> (evaluate (format "window.__reportsSent(~a)" (views:id v))) before)))

(define (cursor-in-view? v)
  (evaluate
    (format (string-append
              "(() => { const v = document.getElementById('view-~a'); const c = document.getElementById('view-~a-point');"
              " if (c === null) return false; const a = v.getBoundingClientRect(); const r = c.getBoundingClientRect();"
              " return r.top >= a.top && r.bottom <= a.bottom; })()")
            (views:id v) (views:id v))))

(define (follows? v)
  (layout:select! v)
  (test-browser:press! page "M-<")
  (do ([k 0 (+ k 1)]) ((= k 60)) (test-browser:press! page "C-n"))
  (settle-all!)
  (cursor-in-view? v))

(define colour "red")
(define coloured '())
(tables:set! views:span-properties 'kept-colour (lambda (v) (list (cons "style" (string-append "color: " colour)))))
(tables:set! views:span-sources
  (lambda (view c start end) (if (memq (views:buffer view) coloured) (list (list 1 4 '((kept-colour . #t)))) '()))
  1000)

(define (settles-on-content-change? v)
  (set! coloured (list (views:buffer v)))
  (call "Profiler.enable")
  (call "Profiler.startPreciseCoverage" '(("callCount" . #t) ("detailed" . #f)))
  (set! colour (if (equal? colour "red") "blue" "red"))
  (settle-all!)
  (let ([n (let ([scripts (vector->list (cdr (assoc "result" (call "Profiler.takePreciseCoverage"))))])
             (apply +
               (map (lambda (script)
                      (apply + (map (lambda (f)
                                      (if (and (equal? "settle" (cdr (assoc "functionName" f)))
                                               (let ([url (cdr (assoc "url" script))])
                                                 (and (>= (string-length url) 0) (string-search url "scroller.js"))))
                                          (cdr (assoc "count" (vector-ref (cdr (assoc "ranges" f)) 0)))
                                          0))
                                    (vector->list (cdr (assoc "functions" script))))))
                    scripts)))])
    (call "Profiler.stopPreciseCoverage")
    (set! coloured '())
    (> n 0)))

(define (string-search s part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length s))
         (or (string=? part (substring s i (+ i (string-length part)))) (loop (+ i 1))))))

(define (step! keys)
  (for-each (lambda (v) (scroll-by-hand! v 300)) (layout:views))
  (mark-views!)
  (test-browser:press! page keys)
  (settle-all!)
  (kept))

(define (works? v)
  (list (settles-on-content-change? v) (facts-told? v) (follows? v)))

(layout:switch-to-buffer (lines "one"))
(settle-all!)

(define (survives! keys removed)
  (let* ([before (length (layout:views))] [after (step! keys)])
    (check-equal? (- before removed) (length after))
    (check-equal? '() (filter (lambda (entry) (not (cdr entry))) after))))

(test "a view's element, its offset and its place survive C-x 2, C-x 3, C-x o, C-x 0 and C-x 1"
  (survives! "C-x 2" 0)
  (layout:switch-to-buffer (lines "two"))
  (settle-all!)
  (survives! "C-x 3" 0)
  (survives! "C-x o" 0)
  (survives! "C-x 0" 1)
  (survives! "C-x 1" (- (length (layout:views)) 1)))

(test "after the layout's changes a view settles on a change of its content, tells its facts and follows the cursor"
  (check-equal? '(#t #t #t) (works? (car (layout:views)))))
