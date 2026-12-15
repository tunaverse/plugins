#!tuna
(import (tuna) (test-browser) (cdp) (cdp page))

;; A view's scrolling box is in the shadow root of the view's element,
;; where no selector on the page reaches. The page is given one function
;; that finds it, so a test's script names the box in one way.
(define (install! page)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Runtime.evaluate"
        (list (cons "expression" "window.scrollBox = (view) => view.shadowRoot.getElementById('scroller'); true")))))
  (void))
