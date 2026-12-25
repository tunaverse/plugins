#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (design-tokens) (options) (buffers) (views) (layout) (sidebar) (files) (files-test) (ui) (file-tree) (file-tree-test))

(define long "a file whose name is much too long for a panel of forty columns.txt")
(file-tree-test:make! "~/app/src/s.txt" "~/app/a.txt" "~/app/b.txt" (string-append "~/app/" long) "~/start.txt")

(define user (layout:selected-view))
(views:set-buffer! user (files:visit (files-test:expand "~/start.txt")))
(options:set! file-tree:roots '("~/app"))
(sidebar:add! "Explorer" 'files file-tree:buffer)
(file-tree-test:quiet!)

(define page (test-browser:open (page-options [width 1200] [height 800] [color-scheme (color-scheme light)])))

(define (query selector) (test-browser:call (lambda () (page-query page selector))))
(define (row n) (list-ref (query ".ui-tree-row") n))
(define (box e) (test-browser:call (lambda () (element-box e))))
(define (user-shows) (path-last (files:path (views:buffer user))))
(define (click! thunk) (thunk) (file-tree-test:quiet!) (test-browser:wait-for-applied page))

(file-tree:show)
(define tree (file-tree:buffer))
(define panel (layout:selected-view))
(file-tree-test:wait-shown tree (list "~/app/src" (string-append "~/app/" long) "~/app/a.txt" "~/app/b.txt"))
(test-browser:wait-for-applied page)

(test "a click anywhere on a file's row shows the file and leaves the tree selected; a double click opens and selects it"
  (click! (lambda () (test-browser:click! page (row 2))))
  (test-runner:wait-for-value "a.txt" user-shows)
  (check (eq? panel (layout:selected-view)))
  (click! (lambda () (test-browser:double-click! page (row 3))))
  (test-runner:wait-for-value "b.txt" user-shows)
  (test-runner:wait-until (lambda () (eq? user (layout:selected-view))))
  (check-equal? #f (views:mark panel)))

(test "a double click on a folder opens it once, and shows no file"
  (click! (lambda () (test-browser:double-click! page (row 0))))
  (file-tree-test:wait-shown tree (list "~/app/src" "~/app/src/s.txt" (string-append "~/app/" long) "~/app/a.txt" "~/app/b.txt"))
  (check-equal? "b.txt" (user-shows)))

(test "a long name is cut to the panel, icons are in one column, and a level is 8 pixels"
  (test-browser:wait-for-applied page)
  (let ([view (box (car (query (format "#view-~a" (views:id panel)))))])
    (check (for-all (lambda (e) (<= (+ (rectangle-x (box e)) (rectangle-width (box e))) (+ (rectangle-x view) (rectangle-width view))))
                    (query ".file-tree-name"))))
  (let ([lefts (map (lambda (e) (rectangle-x (box e))) (query ".file-tree-icon"))])
    (check-equal? (list-ref lefts 0) (list-ref lefts 2))
    (check-equal? 8 (exact (round (- (list-ref lefts 1) (list-ref lefts 0)))))))
