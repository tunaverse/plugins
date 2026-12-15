(import (tuna) (test) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (editing) (options) (tables)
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

;; Nothing a settle draws shows that it ran, so the browser's own count
;; of calls tells.
(define (settles)
  (let ([scripts (vector->list (cdr (assoc "result" (call "Profiler.takePreciseCoverage"))))])
    (apply +
      (map (lambda (script)
             (if (string-contains? (cdr (assoc "url" script)) "scroller.js")
                 (apply + (map (lambda (f)
                                 (if (equal? "settle" (cdr (assoc "functionName" f)))
                                     (cdr (assoc "count" (vector-ref (cdr (assoc "ranges" f)) 0)))
                                     0))
                               (vector->list (cdr (assoc "functions" script)))))
                 0))
           scripts))))

(define (string-contains? s part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length s))
         (or (string=? part (substring s i (+ i (string-length part)))) (loop (+ i 1))))))

(call "Profiler.enable")
(call "Profiler.startPreciseCoverage" '(("callCount" . #t) ("detailed" . #f)))

(define (only-view! b)
  (layout:switch-to-buffer b)
  (settle-all!)
  (settles))

(define (scroller-js) (format "document.getElementById('view-~a')" (views:id (layout:selected-view))))

(define colour "red")
(define coloured (lines "coloured"))

(tables:set! views:span-properties 'settle-colour (lambda (v) (list (cons "style" (string-append "color: " colour)))))
(tables:set! views:span-sources
  (lambda (view c start end) (if (eq? (views:buffer view) coloured) (list (list 1 4 '((settle-colour . #t)))) '()))
  1000)

(define (drawn-colour)
  (evaluate (format "~a.querySelector('[style^=\"color\"]').style.color" (scroller-js))))

(test "a screen that changes only a style drawn in a row settles that view's scroller once"
  (only-view! coloured)
  (check-equal? "red" (drawn-colour))
  (set! colour "blue")
  (settle-all!)
  (check-equal? "blue" (drawn-colour))
  (check-equal? 1 (settles)))

(define faced (lines "faced"))
(define face 'match)

(tables:set! views:span-sources
  (lambda (view c start end) (if (eq? (views:buffer view) faced) (list (list 1 4 (list (cons 'face face)))) '()))
  1000)

(define (drawn-face)
  (evaluate (format "~a.querySelector('[data-face]').getAttribute('data-face')" (scroller-js))))

(test "a screen that changes only a view's content settles that view's scroller once"
  (only-view! faced)
  (check-equal? "match" (drawn-face))
  (set! face 'region)
  (settle-all!)
  (check-equal? "region" (drawn-face))
  (check-equal? 1 (settles)))

;; In lines and cells of the view, from the cursor to the view's bottom
;; and right edges.
(define (cursor-room)
  (let ([room (evaluate
                (format (string-append
                          "(() => { const v = ~a; const c = document.getElementById(v.id + '-point');"
                          " const s = getComputedStyle(v.shadowRoot.getElementById('cell')); const a = v.getBoundingClientRect(); const r = c.getBoundingClientRect();"
                          " return [Math.round((a.top + v.shadowRoot.getElementById('scroller').clientTop + v.shadowRoot.getElementById('scroller').clientHeight - r.bottom) / parseFloat(s.blockSize)),"
                          "         Math.round((a.left + v.shadowRoot.getElementById('scroller').clientLeft + v.shadowRoot.getElementById('scroller').clientWidth - r.right) / parseFloat(s.inlineSize))]; })()")
                        (scroller-js)))])
    (cons (vector-ref room 0) (vector-ref room 1))))

(test "a screen that changes only the scroll margin brings the cursor inside it"
  (only-view! (lines "margin"))
  (let loop ([k 0])
    (test-browser:press! page "C-n")
    (settle-all!)
    (when (and (< k 200) (> (car (cursor-room)) 0)) (loop (+ k 1))))
  (check-equal? 0 (car (cursor-room)))
  (options:set! views:scroll-margin 5)
  (settle-all!)
  (check-equal? 5 (car (cursor-room)))
  (options:set! views:scroll-margin 0))

(test "a screen that changes only the sideways margin brings the cursor inside it"
  (let ([b (buffers:make (buffers:free-name "sideways")
                         (string-append (make-string 300 #\a) "\n" (make-string 600 #\b) "\n"))])
    (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
    (only-view! b)
    (test-browser:press! page "C-e")
    (settle-all!)
    (let ([before (cdr (cursor-room))])
      (check (< 0 before 10))
      (options:set! views:sideways-margin 20)
      (settle-all!)
      (check-equal? 15 (- (cdr (cursor-room)) before)))
    (options:set! views:sideways-margin 5)))
