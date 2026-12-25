#!tuna
(import (tuna) (test) (test-browser) (cdp page) (views) (layout) (buffers) (document) (editing) (views-test settled) (views-test box) (views-test previews))

(define page (test-browser:open (page-options [width 700] [height 500]) views-test/previews:script))

(views-test/box:install! page)

(define b (buffers:make (buffers:free-name "typed at end") (apply string-append (map (lambda (i) (format "line ~a\n" i)) (iota 60)))))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(views-test/settled:evaluate page views-test/settled:install-js)

(define (hidden-carets keys)
  (views:set-point! v (document:length (buffers:document b)))
  (views-test/settled:settle! page (views:id v))
  (views-test/previews:delay! page 150)
  (let ([seen (vector->list (views-test/settled:evaluate page (format "window.__keys(~a, ~a, 3)" (views:id v) keys)))])
    (views-test/previews:wait-for-inputs! page v)
    (views-test/previews:delay! page 0)
    (let frames ([seen seen] [k 0] [hidden '()])
      (cond
        [(null? seen) (reverse hidden)]
        [(or (= (mod k 4) 0) (equal? (car seen) "unseen")) (frames (cdr seen) (+ k 1) hidden)]
        [(and (vector? (car seen)) (vector-ref (car seen) 2)) (frames (cdr seen) (+ k 1) hidden)]
        [else (frames (cdr seen) (+ k 1) (cons (car seen) hidden))]))))

(test "lines typed at the end of a view ahead of Tuna never leave the cursor below its edge"
  (check-equal? '() (hidden-carets "['Enter','a','Enter','Enter','b','c','Enter','d','Enter','Enter','e','f','g','h','Enter','i']"))
  (check-equal? '() (vector->list (views-test/previews:errors page))))
