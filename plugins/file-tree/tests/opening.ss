(import (tuna) (test) (test-runner) (test-user) (options) (hooks) (buffers) (document) (views) (layout) (layout-split) (files) (files-test) (dired) (ui)
        (completion) (sidebar) (file-tree) (file-tree-test))

(define click! file-tree-test:click!)
(define go! file-tree-test:go!)
(define press! file-tree-test:press!)
(define wait-shown file-tree-test:wait-shown)

(file-tree-test:make! "~/app/sub/s.txt" "~/app/a.txt" "~/app/b.txt" "~/app/c.txt" "~/app/d.txt" "~/start.txt")

(define user (layout:selected-view))
(views:set-buffer! user (files:visit (files-test:expand "~/start.txt")))
(options:set! file-tree:roots '("~/app") file-tree:follow? #f)
(sidebar:add! "Explorer" 'files file-tree:buffer)
(file-tree-test:quiet!)
(define b (file-tree:buffer))

(file-tree:show)
(define panel (layout:selected-view))
(define rows '("~/app" "~/app/sub" "~/app/a.txt" "~/app/b.txt" "~/app/c.txt" "~/app/d.txt"))
(wait-shown b rows)

(define (user-shows) (let ([path (files:path (views:buffer user))]) (and path (files:abbreviated-path path))))
(define (wait-user path) (test-runner:wait-for-value path user-shows) (file-tree-test:quiet!))
(define views-shown (length (layout:views)))
(define (in-panel?) (eq? panel (layout:selected-view)))

(test "show selects the panel's view of the tree, which draws no text cursor"
  (check-equal? (list #t b #f) (list (not (eq? panel user)) (views:buffer panel) (views:with-view panel (views:cursor-visible)))))

(test "from the sidebar SPC, C-o and a click show the file in the user's window and leave the tree selected"
  (for-each
    (lambda (key path)
      (go! path)
      (press! key)
      (wait-user path)
      (check-equal? (list #t views-shown) (list (in-panel?) (length (layout:views)))))
    '("SPC" "C-o") '("~/app/a.txt" "~/app/b.txt"))
  (click! "~/app/c.txt")
  (wait-user "~/app/c.txt")
  (check-equal? '(#t "~/app/c.txt" #f) (list (in-panel?) (file-tree-test:at) (views:mark panel))))

(test "RET, f and e, a double click and the middle button open it there and select it"
  (define (opens path open!)
    (layout:select! panel)
    (open!)
    (wait-user path)
    (check-equal? (list path #t) (list path (eq? user (layout:selected-view)))))
  (for-each (lambda (key path) (opens path (lambda () (go! path) (press! key))))
            '("RET" "f" "e") '("~/app/d.txt" "~/app/a.txt" "~/app/b.txt"))
  (opens "~/app/c.txt" (lambda () (click! "~/app/c.txt") (click! "~/app/c.txt" "<double-mouse-1>")))
  (opens "~/app/d.txt" (lambda () (click! "~/app/d.txt" "<mouse-2>"))))

(test "a click on a folder, on its name, icon or chevron, opens and closes it and shows no file"
  (layout:select! panel)
  (click! "~/app/sub")
  (wait-shown b '("~/app" "~/app/sub" "~/app/sub/s.txt" "~/app/a.txt" "~/app/b.txt" "~/app/c.txt" "~/app/d.txt"))
  (press! "RET")
  (wait-shown b rows)
  (check-equal? "~/app/d.txt" (user-shows)))

(test "f on a folder shows its listing in the user's window"
  (go! "~/app/sub")
  (press! "f")
  (test-runner:wait-for-value (string-append (files-test:expand "~/app/sub") "/") (lambda () (dired:folder (views:buffer user)))))

(test "o opens the file in another view than the one selected, and selects it"
  (layout:select! panel)
  (go! "~/app/a.txt")
  (press! "o")
  (file-tree-test:wait-visiting "~/app/a.txt")
  (check (not (in-panel?))))

(test "in an ordinary window RET opens the file in place of the tree, and SPC shows it in another"
  (let ([alone (layout:selected-view)])
    (layout:switch-to-buffer b)
    (file-tree-test:quiet!)
    (go! "~/app/b.txt")
    (press! "SPC")
    (test-runner:wait-until (lambda () (exists (lambda (v) (equal? (files-test:expand "~/app/b.txt") (files:path (views:buffer v)))) (layout:views))))
    (check-equal? (list alone b) (list (layout:selected-view) (views:buffer alone)))
    (go! "~/app/c.txt")
    (press! "RET")
    (file-tree-test:wait-visiting "~/app/c.txt")
    (check (eq? alone (layout:selected-view)))))

(test "C-. acts on the row's file, and a command that asks for a file starts in the folder at point"
  (layout:select! panel)
  (go! "~/app/a.txt")
  (let ([target (exists (lambda (find) (views:with-view panel (find panel))) (views:with-view panel (hooks:entries completion:target-finders)))])
    (check-equal? (list completion:file-category (files-test:expand "~/app/a.txt") "~/app/a.txt" "a.txt")
      (list (completion:target-category target) (completion:target-value target) (completion:target-text target)
            (document:text (buffers:document b) (+ 1 (completion:target-start target)) (- (completion:target-end target) 2)))))
  (check-equal? (string-append (files-test:expand "~/app") "/") (views:with-view panel (files:directory)))
  (go! "~/app/sub")
  (check-equal? (string-append (files-test:expand "~/app/sub") "/") (views:with-view panel (files:directory))))
