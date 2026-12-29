#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (haml) (views) (layout) (buffers) (document) (views-test settled))

(buffers:define-kind page-of-rows (content nodes))
(buffers:define-kind row (draw (lambda (node view) (haml (:div ([class "drawn-row"] [style "height: 22px"]) (views:draw-children view node))))))
(buffers:define-kind nothing (content atom) (draw (lambda (node view) '())))

(define page (test-browser:open (page-options [width 700] [height 600])))
(define v (layout:selected-view))
(define (evaluate js) (views-test/settled:evaluate page js))
(evaluate views-test/settled:install-js)
(define (settle!) (views-test/settled:settle! page (views:id v)))

(define (size! height)
  (test-browser:call (lambda () (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride" (list (cons "width" 700) (cons "height" height) (cons "deviceScaleFactor" 1) (cons "mobile" #f)))))
  (settle!))

;; Such a row's rect is all zeros, as if it stood at the page's corner,
;; above the view.
(test "a row that draws nothing after the last or between two takes no room, and hides none of the others"
  (for-each
    (lambda (rows)
      (for-each
        (lambda (height)
          (let ([b (buffers:make (buffers:free-name "rows") (page-of-rows '() ""))])
            (buffers:splice! b 1 (- (document:length (buffers:document b)) 1)
              (apply document:from-datum (map (lambda (r) (if r (row '() r) (nothing '()))) rows)))
            (size! height)
            (layout:switch-to-buffer b)
            (views:place! v 1 (views:edge center))
            (settle!)
            (let ([seen (lambda () (vector->list (evaluate (string-append "[...document.querySelectorAll('.drawn-row')].map((e) => Math.round(e.getBoundingClientRect().top - e.closest('.view').getBoundingClientRect().top))"))))]
                  [due (map (lambda (i) (* 22 i)) (iota (length (filter values rows))))])
              (check-equal? (list rows height due) (list rows height (seen)))
              (check-equal? (list rows height #t) (list rows height (<= (views:edges-start (views:edges v (test-browser:client page))) 2)))
              (size! 600)
              (check-equal? (list rows height due) (list rows height (seen))))))
        '(500 200 130 90)))
    '(("one" #f) ("one" #f "two") (#f "one") ("one" "two" #f #f))))
