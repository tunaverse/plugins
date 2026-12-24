#!tuna
(import (tuna) (test) (test-user) (kill-ring) (buffers) (views) (layout) (ui) (file-tree) (file-tree-test) (files-test) (actions) (actions-test acting))

(define press! actions-test/acting:press!)
(define action-prompt actions-test/acting:action-prompt)
(define at file-tree-test:at)

(define (right-click! path) (file-tree-test:click! path "<mouse-3>"))

(file-tree-test:make! "~/r/a.txt" "~/r/b.txt" "~/r/c.txt")
(define panel (layout:selected-view))
(define tree (file-tree-test:plant! "Right" '("~/r") '("~/r/a.txt" "~/r/b.txt" "~/r/c.txt")))

(test "a right click puts point on the row and reads an action on its file, which runs on it; C-g ends the read"
  (file-tree-test:go! "~/r/a.txt")
  (right-click! "~/r/c.txt")
  (check-equal? '("~/r/c.txt" "Act on ~/r/c.txt: ") (list (at) (action-prompt)))
  (check-equal? '() (actions-test/acting:quit-action-read! "C-g"))
  (check-equal? #f (action-prompt))
  (right-click! "~/r/b.txt")
  (check-equal? '() (press! "w"))
  (check-equal? '("~/r/b.txt") (kill-ring:current)))

(test "with rows marked it acts on the row clicked, as C-. does on the row at point"
  (ui:set-tree-mark! tree (files-test:expand "~/r/a.txt") #\*)
  (right-click! "~/r/b.txt")
  (let ([clicked (action-prompt)])
    (actions-test/acting:quit-action-read! "C-g")
    (press! "C-.")
    (check-equal? '("Act on ~/r/b.txt: " "Act on ~/r/b.txt: ") (list clicked (action-prompt)))
    (actions-test/acting:quit-action-read! "C-g"))
  (ui:tree-unmark-all tree))

(test "a right click in a tree of another view selects that view and ends its region"
  (test-user:press! "C-SPC C-x 3 C-x o")
  (let ([text (buffers:make "text" "word\n")])
    (views:set-buffer! (layout:selected-view) text)
    (test-user:settle)
    (test-user:click! panel (+ (file-tree-test:label-start tree "~/r/a.txt") 1) "<mouse-3>")
    (check-equal? '(#t "Act on ~/r/a.txt: " #f) (list (eq? panel (layout:selected-view)) (action-prompt) (views:mark panel)))
    (actions-test/acting:quit-action-read! "C-g")))

(test "elsewhere a right click is as it was"
  (let ([text (find (lambda (v) (not (eq? v panel))) (layout:views))])
    (test-user:click! text 2 "<mouse-3>")
    (check-equal? #f (action-prompt))))
