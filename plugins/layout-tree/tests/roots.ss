#!tuna
(import (tuna) (test) (test-runner) (test-user) (layout) (layout-split) (layout-tree) (views) (buffers) (document) (options) (ui)
        (layout-tree-test))

(define a (or (buffers:find "a.txt") (buffers:make "a.txt" "a\n")))

(define side (buffers:make " *side*" "side\n"))

(define outline layout-tree-test:outline)
(define titles layout-tree-test:titles)

(test "the windows tree holds the user's region alone, beside the full tree, each in its own buffer"
  (layout:switch-to-buffer a)
  ((layout-split:display-at-side (layout:direction left) 50 '(columns 20)) side)
  (let ([full (layout-tree:buffer)] [windows (layout-tree:buffer "Windows")])
    (buffers:with-buffer windows (options:set-local! layout-tree:root layout-tree:windows))
    (check-equal? '(" *Layout*" " *Layout: Windows*") (map buffers:name (list full windows)))
    (check-equal? '("Layout" "Windows") (map (lambda (tree) (buffers:with-buffer tree (layout:view-title))) (list full windows)))
    (check (eq? full (layout-tree:buffer "Layout")))
    (check (eq? windows (layout-tree:buffer "Windows")))
    (check (and (layout-tree:buffer? full) (layout-tree:buffer? windows)))
    (check (eq? (document:node-start (layout:region-of (layout:find-view a)))
                (document:node-start (layout-split:user-region))))
    (layout:display-buffer windows layout:display-in-other-view)
    (test-user:settle)
    (check (member "a.txt" (titles windows)))
    (check (not (member " *side*" (titles windows))))
    (layout:display-buffer full layout:display-in-other-view)
    (test-user:settle)
    (check (member " *side*" (titles full)))
    (check-equal? "Screen" (car (titles full)))))

(define (chosen-by name choose)
  (let ([tree (layout-tree:buffer name)])
    (buffers:with-buffer tree (options:set-local! layout-tree:root choose))
    (layout:display-buffer tree layout:display-in-other-view)
    (test-user:settle)
    tree))

(test "a tree whose root finds no part is empty, and one whose root raises or returns no part is empty and says so once"
  (check-equal? '() (outline (chosen-by "None" (lambda () #f))))
  (check-equal? '(("no root") ("not a node"))
    (map (lambda (name choose)
           (map condition-message
                (test-runner:reports-during
                  (lambda ()
                    (check-equal? '() (outline (chosen-by name choose)))
                    (test-user:press! "C-l")))))
         '("Raises" "Wrong")
         (list (lambda () (error 'test "no root")) (lambda () 5)))))

(test "a tree of another root set while it is shown changes at once, and setting the option for every tree reaches those with no root of their own"
  (let ([tree (chosen-by "Moves" layout-tree:windows)])
    (check-equal? "Your windows" (car (titles tree)))
    (buffers:with-buffer tree (options:unset-local! layout-tree:root))
    (test-user:settle)
    (check-equal? "Screen" (car (titles tree)))
    (options:set! layout-tree:root layout-tree:windows)
    (test-user:settle)
    (check-equal? "Your windows" (car (titles tree)))
    (options:unset! layout-tree:root)))

(test "the name of a tree is a string"
  (check-raises (lambda (c) (equal? "not a string" (condition-message c))) (layout-tree:buffer layout-tree:windows)))
