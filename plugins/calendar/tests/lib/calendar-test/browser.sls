#!tuna
(plugin (calendar-test browser))
(import (test-browser) (test-runner) (cdp page))

(define (open width height)
  "Returns a page of the browser WIDTH by HEIGHT, in light colours."
  (test-browser:open (page-options [width width] [height height] [color-scheme (color-scheme light)])))

(define (query page selector) (test-browser:call (lambda () (page-query page selector))))

(define (text element) (test-browser:call (lambda () (element-text element))))

(define (box element) (test-browser:call (lambda () (element-box element))))

;; An element in a hidden column has no box. The guard is inside the call,
;; whose thread would report the raise.
(define (shown page selector)
  "Returns the elements of SELECTOR on PAGE that are drawn."
  (filter (lambda (e) (test-browser:call (lambda () (guard (c [(not (warning-only? c)) #f]) (element-box e) #t))))
    (query page selector)))

(define (open-calendar! page)
  "Runs M-x calendar on PAGE."
  (test-browser:press! page "M-x")
  (test-browser:type! page "calendar:calendar")
  (test-browser:press! page "RET")
  (test-runner:wait-until (lambda () (pair? (query page ".calendar-week")))))

(define (jump! page date)
  "Types DATE at the j prompt of PAGE."
  (test-browser:press! page "j")
  (test-browser:type! page date)
  (test-browser:press! page "RET"))

(define (title page)
  "Returns the title of the calendar's bar that PAGE shows."
  (apply string-append (map text (shown page ".calendar-toolbar-title > span"))))
