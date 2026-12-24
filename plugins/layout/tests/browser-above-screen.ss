#!tuna
(import (tuna) (test) (test-browser) (cdp page) (layout) (layout-float) (buffers) (haml) (tables))

(define page (test-browser:open (page-options [width 800] [height 500])))

(define (first-of selector) (test-browser:call (lambda () (car (page-query page selector)))))

(define (top-and-height selector)
  (let ([box (let ([e (first-of selector)]) (test-browser:call (lambda () (element-box e))))])
    (list (rectangle-y box) (rectangle-height box))))

(test "what is drawn above the screen takes its room from the screen's box, which popups count, and the screen's elements stay as it comes and goes"
  (layout-float:display-palette (buffers:make (buffers:free-name "palette") "one\n"))
  (test-browser:wait-for-applied page)
  (check-equal? '(0 500) (top-and-height ".layout-popups"))
  (let ([screen (first-of ".layout-page-screen")])
    (tables:set! layout:above-screen 'tall (lambda (client) (haml (:div ([style "flex: none; block-size: 100px"])))))
    (test-browser:wait-for-applied page)
    (check-equal? '((100 400) (100 400)) (map top-and-height '(".layout-page-screen" ".layout-popups")))
    (check-equal? (element-backend-node-id screen) (element-backend-node-id (first-of ".layout-page-screen")))
    (tables:remove! layout:above-screen 'tall)
    (test-browser:wait-for-applied page)
    (check-equal? '(0 500) (top-and-height ".layout-page-screen"))
    (check-equal? (element-backend-node-id screen) (element-backend-node-id (first-of ".layout-page-screen")))))
