#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (layout) (layout-float) (views) (buffers) (document) (options)
        (views-test settled))

(define page (test-browser:open (page-options [width 1000] [height 600] [color-scheme (color-scheme light)])))

(views-test/settled:evaluate page views-test/settled:install-js)

(define b (buffers:make "wide" (apply string-append (map (lambda (i) (string-append (make-string 200 #\x) "\n")) (iota 100)))))
(buffers:with-buffer b (options:set-local! views:wrap-lines #f))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (shown-at column text)
  (let* ([popup (buffers:make (buffers:free-name "popup") text)]
         [float (layout-float:show-at! v (+ (document:line-start (buffers:document b) 3) column) popup 'content 'content)])
    (views-test/settled:settle! page (views:id v))
    (let ([found (vector->list
                   (views-test/settled:evaluate page
                     (string-append
                       "(() => { const f = document.querySelector('.float-child'), r = f.getBoundingClientRect(), a = document.querySelector('.view-anchor').getBoundingClientRect();"
                       " return [r.left, r.right, f.scrollWidth - f.clientWidth, a.left].map((x) => Math.round(x)); })()")))])
      (layout-float:close! float)
      (buffers:kill! popup)
      found)))

(define (near? a b) (<= (abs (- a b)) 2))

(define words "a popup of some words\nand more\n")

(test "a popup as wide as its content starts at its place, and near the window's right edge ends there, whole"
  (let ([here (shown-at 10 words)] [there (shown-at 112 words)])
    (check-compare near? (cadddr here) (car here))
    (check-compare near? (cadddr there) (cadr there))
    (check-equal? '(0 0) (list (caddr here) (caddr there)))
    (check-compare near? (- (cadr here) (car here)) (- (cadr there) (car there)))))

(test "a popup too wide for either side of its place moves along the window's edge, whole, and one wider than the window is as wide as it"
  (let ([wide (shown-at 60 (make-string 90 #\y))] [wider (shown-at 60 (make-string 190 #\y))])
    (check (<= 0 (car wide) (cadr wide) 1000))
    (check-equal? 0 (caddr wide))
    (check-equal? '(0 1000) (list (car wider) (cadr wider)))))
