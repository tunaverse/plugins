#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (layout) (views) (haml) (isearch) (ui) (ui-test forest))

(define page (test-browser:open (page-options [width 310] [height 800])))

(define (query selector) (test-browser:call (lambda () (page-query page selector))))
(define (left e) (rectangle-x (test-browser:call (lambda () (element-box e)))))

(define levels (map (lambda (n) (format "level-~a" n)) (iota 10)))
(define long "a-label-longer-than-the-view-that-ends-in-needle")

(define f
  (apply ui-test/forest:grow (cons #f '((open . "level-0")))
    (map (lambda (key below) (list key below)) levels
      (append (map (lambda (key) (cons 'open key)) (cdr levels)) (list long)))))

(define b
  (ui-test/forest:show!
    (ui:make-tree "*deep*" (ui-test/forest:children f)
      (lambda (row view label open?) (list (haml (:span "attribute ")) label))
      (ui-test/forest:parent f))))

(define (settled-left)
  (test-browser:wait-for-applied page)
  (left (car (query ".ui-tree"))))

(define start (settled-left))

(test "a tree ten levels deep in a view 40 columns wide stays where it is as point goes down to a long label near the edge"
  (check-equal? (map (lambda (key) start) (cons long levels))
    (map (lambda (key) (ui-test/forest:go! key) (settled-left)) (append levels (list long)))))

(test "a search that stops in the part of a label cut off marks its row and leaves the tree where it is"
  (ui-test/forest:go! "level-0")
  (test-browser:press! page "C-s n e e d l e")
  (check-equal? (list long start) (list (ui-test/forest:at) (settled-left)))
  (check-equal? 1 (length (query "[data-face~=match]")))
  (check-equal? 1 (length (query ".ui-tree-row[aria-current=true][aria-level='11']")))
  (test-browser:press! page "C-g")
  (check-equal? (list "level-0" start) (list (ui-test/forest:at) (settled-left))))
