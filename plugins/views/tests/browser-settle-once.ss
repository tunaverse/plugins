#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (views) (layout) (layout-split) (buffers) (editing)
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

(test "a screen that changes one of three views settles that view's scroller once and the others not at all"
  (layout:switch-to-buffer (lines "one"))
  (test-browser:press! page "C-x 2")
  (layout:switch-to-buffer (lines "two"))
  (test-browser:press! page "C-x 2")
  (layout:switch-to-buffer (lines "three"))
  (settle-all!)
  (call "Profiler.enable")
  (call "Profiler.startPreciseCoverage" '(("callCount" . #t) ("detailed" . #f)))
  (settles)
  (test-browser:type! page "x")
  (settle-all!)
  (check-equal? 1 (settles))
  (call "Profiler.stopPreciseCoverage"))
