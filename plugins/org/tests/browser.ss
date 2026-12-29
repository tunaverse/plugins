#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (design-tokens) (faces-test) (views) (layout)
        (buffers) (document) (modes) (syntax-highlighting) (org))

(define page (test-browser:open (page-options [width 390] [height 844] [color-scheme (color-scheme light)])))
(define b (buffers:make "walk.org" "* Map\n[[*Camp *here*][Go]]\n** Camp *here*\ntext\n"))
(modes:set-major-mode org:mode b)
(layout:switch-to-buffer b)
(test-runner:wait-until (lambda () (eqv? (syntax-highlighting:data-version b) (buffers:version b))))
(test-browser:wait-for-applied page)

(define (element name) (car (page-query page (format "[data-face='~a']" name))))
(define (colour name) (test-browser:call (lambda () (element-style (element name) "color"))))
(define (heading)
  (check (not (equal? (colour "org.level-1") (colour "org.level-2"))))
  (check-equal? (colour "org.level-2") (colour "markup.strong")))

(test "bold in a heading keeps its level's colour, in both themes, light and dark"
  (heading)
  (faces-test:color-scheme! page #t)
  (heading)
  (faces-test:set-case! page #t "")
  (heading)
  (faces-test:color-scheme! page #f)
  (heading))

(test "the browser click goes to the heading and TAB folds it"
  (test-browser:click! page (test-browser:call (lambda () (element "markup.link"))))
  (check-equal? 3 (document:line (buffers:document b) (views:point (layout:selected-view))))
  (test-browser:press! page "TAB")
  (test-runner:wait-until (lambda () (pair? (views:folds-at (layout:selected-view) (- (document:line-start (buffers:document b) 4) 1))))))

(test "a click on a box updates the count on the page, and M-S-RET adds an unchecked sibling"
  (let ([b (buffers:make "pack.org" "* List [0/1]\n- [ ] Map\n")])
    (modes:set-major-mode org:mode b)
    (layout:switch-to-buffer b)
    (test-runner:wait-until (lambda () (eqv? (syntax-highlighting:data-version b) (buffers:version b))))
    (test-browser:wait-for-applied page)
    (test-browser:click! page (test-browser:call (lambda () (element "org.checkbox"))))
    (check-equal? "* List [1/1]\n- [X] Map\n" (document:text (buffers:document b)))
    (test-browser:press! page "C-e M-S-RET")
    (test-browser:type! page "Tea")
    (check-equal? "* List [1/2]\n- [X] Map\n- [ ] Tea\n" (document:text (buffers:document b)))
    (test-runner:wait-until (lambda () (eqv? (syntax-highlighting:data-version b) (buffers:version b))))
    (test-browser:wait-for-applied page)
    (check-equal? 2 (test-browser:call (lambda () (length (page-query page "[data-face='org.checkbox']")))))))
