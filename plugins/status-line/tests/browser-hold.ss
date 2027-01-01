#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (buffers) (layout) (layout-split) (timers) (status-line))

(define page (test-browser:open (page-options [width 400] [height 700])))

(layout:switch-to-buffer (buffers:make (buffers:free-name "held") "one\n"))
(test-browser:press! page "C-x 2")

;; Chromium takes a finger on a thin line to the text beside it, so the
;; finger's events are given to the status line itself.
(define (finger! type)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Runtime.evaluate"
        (list (cons "expression"
                (format "(() => { const line = document.querySelector('.status-line'); const r = line.getBoundingClientRect();
                           line.dispatchEvent(new PointerEvent('~a', { bubbles: true, cancelable: true, pointerType: 'touch', isPrimary: true, pointerId: 2, clientX: r.left + 20, clientY: r.top + r.height / 2 })); })()"
                  type)))))))

(define (pause)
  (timers:sleep 0.8)
  (test-browser:wait-for-applied page))

(test "a finger held on a status line deletes no view"
  (let ([views (length (layout:views))])
    (finger! "pointerdown")
    (pause)
    (finger! "pointerup")
    (pause)
    (check-equal? views (length (layout:views)))))
