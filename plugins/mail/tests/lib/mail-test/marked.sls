#!tuna
(plugin (mail-test marked))
(import (tuna) (test-browser) (cdp page) (test-runner) (layout) (views) (line-picker) (flash-test) (views-test settled))

(define (%during! page keys ready? look)
  (test-browser:press! page keys)
  (test-runner:wait-until ready?)
  (views-test/settled:settle! page (views:id (layout:selected-view)))
  (let ([seen (look)])
    (test-browser:press! page "C-g")
    seen))

(define (during-jump! page typed pattern matches look)
  (%during! page (string-append "C-c ; " typed)
    (lambda () (equal? (format "Flash [~a] (~a): " pattern matches) (flash-test:prompt (test-browser:client page))))
    look))

(define (during-line-picker! page typed look)
  (%during! page (string-append "M-s l " typed)
    (lambda () (test-browser:call (lambda () (pair? (page-query page "[data-face=\"highlight\"]")))))
    look))
