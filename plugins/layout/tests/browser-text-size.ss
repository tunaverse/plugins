#!tuna
(import (tuna) (test) (test-browser) (cdp page) (layout))

(define page (test-browser:open (page-options [width 390] [height 700])))

(test "a phone's browser is told to leave the size of text alone"
  (check-equal? '("100%")
    (test-browser:call (lambda () (map (lambda (el) (element-style el "text-size-adjust")) (page-query page "html"))))))
