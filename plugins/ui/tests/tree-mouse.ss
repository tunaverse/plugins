#!tuna
(import (tuna) (test) (test-runner) (test-user) (layout) (views) (buffers) (document) (commands) (keys) (tables) (editing) (faces) (ui) (ui-test) (ui-test forest))

(define view ui-test:view)
(define shown ui-test/forest:keys)
(define at ui-test/forest:at)

(define f (ui-test/forest:grow '(#f (closed . "a") "b" "c" "d" "e") '("a" "a1")))
(define b (ui-test/forest:plant! f "*mouse*"))

(define (element key class)
  (let ([row (find (lambda (e) (equal? key (test-user:element-text (car (test-user:elements e "ui-tree-label")))))
                   (ui-test:elements (view) "ui-tree-row"))])
    (if (equal? class "ui-tree-row") row (car (test-user:elements row class)))))

(define click!
  (case-lambda
    [(key) (click! key "ui-tree-row" "<mouse-1>")]
    [(key class mouse-key) (test-user:click-element! (element key class) mouse-key) (ui-test/forest:quiet!)]))

(define (click-text! key mouse-key)
  (ui-test:click-at! (view) (+ (ui-test/forest:label-start b key) 1) mouse-key)
  (ui-test/forest:quiet!))

(define (marked) (map ui:tree-row-key (ui:tree-marked-rows b #\*)))

(test "a click on a branch's row, its label or its chevron opens and closes it, with point on it"
  (views:set-point! (view) (ui-test/forest:label-start b "d"))
  (for-each
    (lambda (class)
      (click! "a" class "<mouse-1>")
      (check-equal? '(("a" "a1" "b" "c" "d" "e") "a") (list (shown b) (at)))
      (click! "a" class "<mouse-1>")
      (check-equal? '("a" "b" "c" "d" "e") (shown b)))
    '("ui-tree-row" "ui-tree-row-content" "ui-tree-label" "ui-tree-chevron"))
  (click-text! "c" "<mouse-1>")
  (check-equal? '(("a" "b" "c" "d" "e") "c" #f) (list (shown b) (at) (views:mark (view)))))

(test "a double click opens a branch once and selects no text"
  (for-each
    (lambda (class)
      (click! "a" class "<mouse-1>")
      (click! "a" class "<double-mouse-1>")
      (check-equal? '(("a" "a1" "b" "c" "d" "e") ()) (list (shown b) (views:region-bounds (view))))
      (ui:collapse-tree-row! b "a"))
    '("ui-tree-label" "ui-tree-chevron")))

(tables:define-table leaf-keys)
(define opened '())
(commands:define-command (open-leaf [row (ui:chosen-tree-row)]) "Notes the row." (set! opened (cons (ui:tree-row-key row) opened)))

(test "a click runs the binding of the clicked row's own keymap, and a branch's chevron still toggles it"
  (keys:bind! leaf-keys "<mouse-1>" open-leaf)
  (ui-test/forest:set-keymap! f "b" leaf-keys)
  (ui-test/forest:set-keymap! f "a" leaf-keys)
  (ui-test/forest:refresh! b)
  (click! "b" "ui-tree-label" "<mouse-1>")
  (click! "a" "ui-tree-label" "<mouse-1>")
  (check-equal? '(("a" "b") ("a" "b" "c" "d" "e")) (list opened (shown b)))
  (click! "a" "ui-tree-chevron" "<mouse-1>")
  (check-equal? '(("a" "b") ("a" "a1" "b" "c" "d" "e")) (list opened (shown b)))
  (ui:collapse-tree-row! b "a"))

(test "each row lights under the pointer, and the tree around them does not"
  (define (state e) (ui-test:mark-state e))
  (check-equal? '(#f) (map state (ui-test:elements (view) "ui-tree")))
  (check-equal? '(clickable clickable clickable clickable clickable) (map state (ui-test:elements (view) "ui-tree-row"))))

(test "C- and s-<mouse-1> toggle a row's mark, and S-<mouse-1> marks every row from point to the click, either way"
  (click! "b" "ui-tree-row" "C-<mouse-1>")
  (click! "d" "ui-tree-label" "s-<mouse-1>")
  (check-equal? '(("b" "d") "d") (list (marked) (at)))
  (click! "b" "ui-tree-label" "C-<mouse-1>")
  (check-equal? '("d") (marked))
  (ui:tree-unmark-all b)
  (click-text! "b" "<mouse-1>")
  (click! "d" "ui-tree-label" "S-<mouse-1>")
  (check-equal? '(("b" "c" "d") "d" #f) (list (marked) (at) (views:mark (view))))
  (ui:tree-unmark-all b)
  (click! "c" "ui-tree-label" "<mouse-1>")
  (click! "a" "ui-tree-label" "S-<mouse-1>")
  (check-equal? '(("a" "b" "c") "a") (list (marked) (at)))
  (ui:tree-unmark-all b)
  (click! "a" "ui-tree-label" "S-<mouse-1>")
  (check-equal? '(("a") "a") (list (marked) (at)))
  (ui:tree-unmark-all b))

(test "ui:set-tree-drop-row! draws one row as a drop's target, in every view, until #f, and keeps it by its key"
  (define (targets)
    (map (lambda (e) (test-user:element-text (car (test-user:elements e "ui-tree-label"))))
         (filter (lambda (e) (test-user:element-attribute e "data-ui-drop")) (ui-test:elements (view) "ui-tree-row"))))
  (check-equal? '() (targets))
  (ui:set-tree-drop-row! b "d")
  (check-equal? '("d") (targets))
  (ui:set-tree-drop-row! b "a")
  (ui-test/forest:set-below! f #f '("z" (closed . "a") "b"))
  (ui-test/forest:refresh! b)
  (check-equal? '("a") (targets))
  (ui:set-tree-drop-row! b #f)
  (check-equal? '() (targets))
  (check-equal? "no row of the tree has the key"
    (guard (c [(assertion-violation? c) (condition-message c)]) (ui:set-tree-drop-row! b "gone"))))
