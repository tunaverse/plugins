#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (design-tokens) (agents) (agents-test) (views) (layout) (agent-list) (agent-list-test)
        (views-test settled))

(agent-list-test:make-projects!)
(agent-list-test:working "Images" agent-list-test:shop)
(agent-list-test:working "Tests" agent-list-test:shop)
(agent-list-test:desk!)
(layout:display-buffer (agent-list-test:tree))

;; No mouse event is sent to this page: Chromium answers no touch after
;; a wheel made through the same session.
(define page (test-browser:open (page-options [width 390] [height 844])))

(views-test/settled:evaluate page views-test/settled:install-js)

(define (settle!)
  (test-user:settle)
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id (agent-list-test:view))))

(define (call method parameters) (test-browser:call (lambda () (cdp-call (page-session page) method parameters))))

(call "Emulation.setTouchEmulationEnabled" (list (cons "enabled" #t) (cons "maxTouchPoints" 5)))

(define (query selector) (test-browser:call (lambda () (page-query page selector))))

(define (tap! e)
  (let ([r (test-browser:call (lambda () (element-box e)))])
    (call "Input.dispatchTouchEvent"
      (list (cons "type" "touchStart")
            (cons "touchPoints" (vector (list (cons "x" (+ (rectangle-x r) (/ (rectangle-width r) 2.0))) (cons "y" (+ (rectangle-y r) (/ (rectangle-height r) 2.0))) (cons "id" 1))))))
    (call "Input.dispatchTouchEvent" (list (cons "type" "touchEnd") (cons "touchPoints" (vector))))))

(define (shown-buttons)
  (map (lambda (e) (test-browser:call (lambda () (element-attribute e "aria-label"))))
       (filter (lambda (e) (test-browser:call (lambda () (not (equal? "none" (element-style e "display")))))) (query ".ui-tree-row .ui-action"))))

(test "a tap on a row's mark shows its buttons and opens nothing; a tap on one acts; a tap on the row opens its agent"
  (settle!)
  (check-equal? '() (shown-buttons))
  (tap! (cadr (query ".agent-list-agent > .agent-list-mark")))
  (test-runner:wait-for-value "Tests" agent-list-test:at)
  (settle!)
  (check-equal? '(("Stop its turn") ()) (list (shown-buttons) (agent-list-test:take-done!)))
  (tap! (find (lambda (e) (test-browser:call (lambda () (not (equal? "none" (element-style e "display")))))) (query ".ui-tree-row .ui-action")))
  (test-runner:wait-for-value '((stop "Tests")) agent-list-test:take-done!)
  (settle!)
  (tap! (car (query ".agent-list-title")))
  (test-runner:wait-for-value '((open "Images")) agent-list-test:take-done!))
