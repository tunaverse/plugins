#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (layout) (layout-split) (views) (tables) (keys) (design-tokens) (editing) (ui) (ui-test forest))

(define page (test-browser:open (page-options [width 1200] [height 800] [color-scheme (color-scheme light)])))

(define (query selector) (test-browser:call (lambda () (page-query page selector))))
(define (background e) (test-browser:call (lambda () (element-style e "background-image"))))
(define (left e) (rectangle-x (test-browser:call (lambda () (element-box e)))))

(define f (ui-test/forest:grow '(#f "a" (closed . "b") (closed . "c")) '("b" "b1") '("c" "c1")))
(define b (ui-test/forest:plant! f "*page*"))

(define (click! e)
  (test-browser:click! page e)
  (ui-test/forest:quiet!)
  (test-browser:wait-for-applied page))

(test "a click past the end of a branch's label opens it, and the row under the pointer alone lights up"
  (test-browser:wait-for-applied page)
  (click! (cadr (query ".ui-tree-row")))
  (check-equal? '("a" "b" "b1" "c") (ui-test/forest:keys b))
  (check-equal? '(#f #t #f #f) (map (lambda (e) (not (equal? "none" (background e)))) (query ".ui-tree-row")))
  (check-equal? '("none") (map background (query ".ui-tree")))
  (check-equal? '(#t #t) (let ([lefts (map left (query ".ui-tree-label"))]) (list (= (car lefts) (cadr lefts) (cadddr lefts)) (< (cadr lefts) (caddr lefts))))))

(test "a click below the last row opens nothing"
  (test-browser:press-button! page (car (query (format "#view-~a" (views:id (layout:selected-view))))))
  (test-browser:release-button! page)
  (ui-test/forest:quiet!)
  (check-equal? '(("a" "b" "b1" "c") "c") (list (ui-test/forest:keys b) (ui-test/forest:at))))

(tables:define-table leaf-keys)

(test "a row whose own keymap takes the click lights once, over the whole row"
  (keys:bind! leaf-keys "<mouse-1>" keys:keyboard-quit)
  (ui-test/forest:set-keymap! f "a" leaf-keys)
  (ui-test/forest:refresh! b)
  (test-browser:wait-for-applied page)
  (click! (car (query ".ui-tree-row")))
  (check-equal? '(#t #t) (list (not (equal? "none" (background (car (query ".ui-tree-row")))))
                               (equal? "none" (background (car (query ".ui-tree-row-content")))))))

(test "the row at point is filled, and outlined only in the selected view; a marked row differs by its weight too"
  (define (styles key)
    (test-browser:wait-for-applied page)
    (let ([e (cadr (query (format "#view-~a .ui-tree-row" (views:id v))))])
      (test-browser:call (lambda () (map (lambda (property) (element-style e property)) (list "outline-style" key))))))
  (define v (layout:selected-view))
  (ui-test/forest:go! "b")
  (let ([plain (cadr (styles "font-weight"))] [filled (styles "background-color")])
    (test-browser:press! page "C-x 2 C-x o")
    (check-equal? '("solid" "none") (list (car filled) (car (styles "background-color"))))
    (check-equal? (cadr filled) (cadr (styles "background-color")))
    (check (not (equal? "rgba(0, 0, 0, 0)" (cadr filled))))
    (ui:set-tree-mark! b "b" #\*)
    (check (not (equal? plain (cadr (styles "font-weight")))))))

(test "under forced colours a drop's outline stands out from a marked row's fill"
  (define (media! value)
    (test-browser:call
      (lambda ()
        (cdp-call (page-session page) "Emulation.setEmulatedMedia"
          (list (cons "features" (vector (list (cons "name" "forced-colors") (cons "value" value)))))))))
  (define (style e property) (test-browser:call (lambda () (element-style e property))))
  (ui:set-tree-mark! b "b" #\*)
  (ui:set-tree-drop-row! b "b")
  (test-browser:wait-for-applied page)
  (media! "active")
  (let ([row (car (query ".ui-tree-row[data-ui-drop]"))] [content (car (query ".ui-tree-row[data-ui-drop] > .ui-tree-row-content"))])
    (check-equal? "double" (style content "outline-style"))
    (check (not (equal? (style content "outline-color") (style row "background-color")))))
  (media! "none")
  (ui:set-tree-drop-row! b #f))

(define (tops selector) (map (lambda (e) (rectangle-y (test-browser:call (lambda () (element-box e))))) (query selector)))

(test "a tree that has its rows when it is first drawn opens at its top, and a row that comes in above shows"
  (define (rows from) (map (lambda (i) (ui:tree-leaf i (format "row ~a" i) #f)) (list-tail (iota 101) from)))
  (let ([given (ui:make-tree "*given*" (lambda (row) (rows 1)))])
    (define (top-gap)
      (test-browser:wait-for-applied page)
      (let ([view (format "#view-~a" (views:id (layout:selected-view)))])
        (exact (- (car (tops (string-append view " .ui-tree-row"))) (car (tops view))))))
    (ui:set-tree-rows! given #f (rows 1))
    (layout:switch-to-buffer given)
    (check-equal? 0 (top-gap))
    (ui:set-tree-rows! given #f (rows 0))
    (check-equal? '(0 0) (list (top-gap) (ui:tree-row-key (car (ui:tree-rows given)))))))
