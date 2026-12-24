#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (ask) (buffers) (views) (layout) (keys) (files) (ui) (file-tree) (files-test) (file-tree-test))

(define make! file-tree-test:make!)
(define wait-shown file-tree-test:wait-shown)
(define press! file-tree-test:press!)
(define at file-tree-test:at)
(define marked file-tree-test:marked)
(define view file-tree-test:view)

(options:set! ask:yes-or-no-reader (files-test:answer #t))
(options:set! ask:y-or-n-reader (files-test:answer #t))

(define tree (file-tree-test:plant! "Drag" '() '()))

(define (show! root expected)
  (buffers:with-buffer tree (options:set-local! file-tree:roots (list root)))
  (wait-shown tree expected))

(define (place path) (test-user:settle) (+ (file-tree-test:label-start tree path) 1))

(define press-row!
  (case-lambda
    [(path) (press-row! path "<down-mouse-1>")]
    [(path key) (test-user:press-button! (view) (place path) key)]))
(define (move-over! path) (test-user:move-pointer! (place path)))
(define (release-over! path) (test-user:release-button! (place path)) (file-tree-test:quiet!))

(define drag!
  (case-lambda
    [(from to) (drag! from to "<down-mouse-1>")]
    [(from to key) (press-row! from key) (move-over! to) (release-over! to)]))

(define (questions-of thunk) (files-test:questions) (thunk) (files-test:questions))

;; An only root has no row to mark, so the whole tree is.
(define (targets)
  (test-user:settle)
  (append (if (null? (test-user:elements (test-user:screen) "file-tree-drop-in-root")) '() '(root)) (marked-folders)))

(define (marked-folders)
  (map (lambda (row) (test-user:element-text (car (test-user:elements row "ui-tree-label"))))
       (filter (lambda (e) (test-user:element-attribute e "data-ui-drop")) (test-user:elements (test-user:screen) "ui-tree-row"))))

(define all '("~/d/one" "~/d/one/deep" "~/d/one/in.txt" "~/d/two" "~/d/a.txt" "~/d/b.txt" "~/d/c.txt"))
(make! "~/d/one/deep/" "~/d/one/in.txt" "~/d/two/" "~/d/a.txt" "~/d/b.txt" "~/d/c.txt")
(show! "~/d" '("~/d/one" "~/d/two" "~/d/a.txt" "~/d/b.txt" "~/d/c.txt"))
(file-tree-test:open! tree "~/d/one" all)

(test "while a row is dragged only the folder that would take it is marked, and no text is selected"
  (press-row! "~/d/a.txt")
  (check-equal? '("~/d/a.txt" ()) (list (at) (targets)))
  (for-each
    (lambda (over expected) (move-over! over) (check-equal? expected (targets)))
    '("~/d/two" "~/d/one/in.txt" "~/d/one/deep" "~/d/b.txt" "~/d/a.txt" "~/d/one")
    '(("two") ("one") ("deep") () () ("one")))
  (check-equal? #f (views:mark (view)))
  (release-over! "~/d/a.txt")
  (check-equal? '(() () #f "~/d/a.txt") (list (targets) (files-test:questions) (views:mark (view)) (at))))

(test "a drop on the row, on its folder, outside the tree or, for a folder, inside it does nothing"
  (check-equal? '()
    (questions-of
      (lambda ()
        (drag! "~/d/a.txt" "~/d/a.txt")
        (drag! "~/d/a.txt" "~/d/b.txt")
        (drag! "~/d/one" "~/d/one/deep")
        (drag! "~/d/one" "~/d/one/in.txt")
        (press-row! "~/d/a.txt")
        (move-over! "~/d/two")
        (check-equal? '("two") (targets))
        (test-user:release-button! #f)
        (file-tree-test:quiet!)
        (check-equal? '() (targets)))))
  (check-equal? all (file-tree-test:shown tree)))

(test "a top folder is not dragged, not onto another either"
  (make! "~/other/o.txt")
  (buffers:with-buffer tree (options:set-local! file-tree:roots '("~/d" "~/other")))
  (wait-shown tree (append '("~/d") all '("~/other" "~/other/o.txt")))
  (press-row! "~/d")
  (move-over! "~/other")
  (check-equal? '() (targets))
  (check-equal? '() (questions-of (lambda () (release-over! "~/other"))))
  (press-row! "~/d/a.txt")
  (move-over! "~/other/o.txt")
  (check-equal? '("other") (targets))
  (release-over! "~/d/b.txt")
  (show! "~/d" all))

(test "a folder and a file in it, both marked, are dragged as one"
  (options:set! ask:y-or-n-reader (files-test:answer #f))
  (for-each (lambda (path) (ui:set-tree-mark! tree (files-test:expand path) #\*)) '("~/d/one" "~/d/one/in.txt"))
  (check-equal? '("Move one to ~/d/two/? ") (questions-of (lambda () (drag! "~/d/one/in.txt" "~/d/two"))))
  (ui:tree-unmark-all tree))

(test "a no moves nothing; a yes moves the row alone into the folder, and a drop on a file into the file's folder"
  (options:set! ask:y-or-n-reader (files-test:answer #f))
  (check-equal? '("Move a.txt to ~/d/two/? ") (questions-of (lambda () (drag! "~/d/a.txt" "~/d/two"))))
  (check-equal? all (file-tree-test:shown tree))
  (options:set! ask:y-or-n-reader (files-test:answer #t))
  (check-equal? '("Move a.txt to ~/d/one/? ") (questions-of (lambda () (drag! "~/d/a.txt" "~/d/one/in.txt"))))
  (wait-shown tree '("~/d/one" "~/d/one/deep" "~/d/one/a.txt" "~/d/one/in.txt" "~/d/two" "~/d/b.txt" "~/d/c.txt"))
  (check-equal? "~/d/one/a.txt" (at)))

(test "a drag of a marked row moves all the marked, less those already there; one of an unmarked row moves it alone"
  (ui:set-tree-mark! tree (files-test:expand "~/d/one/a.txt") #\*)
  (ui:set-tree-mark! tree (files-test:expand "~/d/b.txt") #\*)
  (check-equal? '("Move a.txt to ~/d/? ")
    (questions-of
      (lambda ()
        (press-row! "~/d/b.txt")
        (move-over! "~/d/c.txt")
        (check-equal? '(root) (targets))
        (release-over! "~/d/c.txt")
        (check-equal? '() (targets)))))
  (wait-shown tree '("~/d/one" "~/d/one/deep" "~/d/one/in.txt" "~/d/two" "~/d/a.txt" "~/d/b.txt" "~/d/c.txt"))
  (check-equal? '("Move c.txt to ~/d/one/? ") (questions-of (lambda () (drag! "~/d/c.txt" "~/d/one"))))
  (wait-shown tree '("~/d/one" "~/d/one/deep" "~/d/one/c.txt" "~/d/one/in.txt" "~/d/two" "~/d/a.txt" "~/d/b.txt"))
  (check-equal? '("Move 2 files to ~/d/one/? ") (questions-of (lambda () (drag! "~/d/a.txt" "~/d/one"))))
  (wait-shown tree '("~/d/one" "~/d/one/deep" "~/d/one/a.txt" "~/d/one/b.txt" "~/d/one/c.txt" "~/d/one/in.txt" "~/d/two"))
  (ui:tree-unmark-all tree))

(test "with C- or M- a drag copies, asking so, and with file-tree:confirm-drags? off nothing asks"
  (check-equal? '("Copy a.txt to ~/d/two/? ") (questions-of (lambda () (drag! "~/d/one/a.txt" "~/d/two" "C-<down-mouse-1>"))))
  (wait-shown tree '("~/d/one" "~/d/one/deep" "~/d/one/a.txt" "~/d/one/b.txt" "~/d/one/c.txt" "~/d/one/in.txt" "~/d/two" "~/d/two/a.txt"))
  (buffers:with-buffer tree (options:set-local! file-tree:confirm-drags? #f))
  (make! "~/d/top.txt")
  (test-runner:wait-until (lambda () (member "~/d/top.txt" (file-tree-test:shown tree))))
  (check-equal? '()
    (questions-of
      (lambda ()
        (drag! "~/d/one/a.txt" "~/d/top.txt" "M-<down-mouse-1>")
        (wait-shown tree '("~/d/one" "~/d/one/deep" "~/d/one/a.txt" "~/d/one/b.txt" "~/d/one/c.txt" "~/d/one/in.txt" "~/d/two" "~/d/two/a.txt" "~/d/a.txt" "~/d/top.txt"))
        (drag! "~/d/one/b.txt" "~/d/top.txt")
        (wait-shown tree '("~/d/one" "~/d/one/deep" "~/d/one/a.txt" "~/d/one/c.txt" "~/d/one/in.txt" "~/d/two" "~/d/two/a.txt" "~/d/a.txt" "~/d/b.txt" "~/d/top.txt"))))))

(define crowded '("~/e/to" "~/e/b.txt" "~/e/c.txt"))
(make! "~/e/to/" "~/e/b.txt" "~/e/c.txt")
(show! "~/e" crowded)

(test "C-g ends the drag: the mark goes, and the release moves nothing"
  (press-row! "~/e/b.txt")
  (move-over! "~/e/to")
  (check-equal? '("to") (targets))
  (press! "C-g")
  (check-equal? '() (targets))
  (move-over! "~/e/to")
  (check-equal? '() (targets))
  (release-over! "~/e/to")
  (check-equal? crowded (file-tree-test:shown tree)))

(test "rows that come and go during a drag change neither the file dragged nor the folder"
  (press-row! "~/e/c.txt")
  (move-over! "~/e/to")
  (delete-file (files-test:expand "~/e/b.txt"))
  (make! "~/e/a.txt" "~/e/early/")
  (wait-shown tree '("~/e/early" "~/e/to" "~/e/a.txt" "~/e/c.txt"))
  (check-equal? '("to") (targets))
  (release-over! "~/e/to")
  (wait-shown tree '("~/e/early" "~/e/to" "~/e/to/c.txt" "~/e/a.txt")))

(make! "~/l/real/in.txt" "~/l/other/")
(files-test:symlink! "~/l/real" "~/l/link")

(test "under a link a file's own folder, a folder's own rows and the link's take no drop, whichever name they are shown by"
  (show! "~/l" '("~/l/link" "~/l/other" "~/l/real"))
  (file-tree-test:open! tree "~/l/link" '("~/l/link" "~/l/link/in.txt" "~/l/other" "~/l/real"))
  (for-each
    (lambda (from to)
      (press-row! from)
      (move-over! to)
      (check-equal? '() (targets))
      (check-equal? '() (questions-of (lambda () (release-over! to)))))
    '("~/l/link/in.txt" "~/l/link/in.txt" "~/l/real" "~/l/link" "~/l/link")
    '("~/l/real" "~/l/link" "~/l/link" "~/l/link" "~/l/link/in.txt"))
  (buffers:with-buffer tree (options:set-local! file-tree:confirm-drags? #t))
  (options:set! ask:y-or-n-reader (files-test:answer #f))
  (check-equal? '("Move link to ~/l/other/? " "Move in.txt to ~/l/other/? ")
    (questions-of (lambda () (drag! "~/l/link" "~/l/other") (drag! "~/l/link/in.txt" "~/l/other"))))
  (options:set! ask:y-or-n-reader (files-test:answer #t))
  (show! "~/e" '("~/e/early" "~/e/to" "~/e/to/c.txt" "~/e/a.txt")))

(test "a press and a release on a row is a click still, S- a range, and C- a mark"
  (file-tree-test:click! "~/e/early")
  (file-tree-test:click! "~/e/to")
  (wait-shown tree '("~/e/early" "~/e/to" "~/e/a.txt"))
  (test-user:click-element! (car (test-user:elements (file-tree-test:row-element "~/e/to") "ui-tree-chevron")))
  (wait-shown tree '("~/e/early" "~/e/to" "~/e/to/c.txt" "~/e/a.txt"))
  (test-user:click! (view) (place "~/e/early") "C-<mouse-1>")
  (check-equal? '("~/e/early") (marked tree #\*))
  (test-user:click! (view) (place "~/e/to/c.txt") "S-<mouse-1>")
  (check-equal? '(("~/e/early" "~/e/to" "~/e/to/c.txt") #f) (list (marked tree #\*) (views:mark (view))))
  (ui:tree-unmark-all tree))

(test "a press selects the tree from another view, and a move or a release over that view marks and moves nothing"
  (let* ([panel (view)] [text (buffers:make "text" "some text\n")])
    (test-user:press! "C-x 3 C-x o")
    (views:set-buffer! (view) text)
    (test-user:settle)
    (test-user:press-button! panel (place "~/e/a.txt"))
    (check (eq? panel (view)))
    (move-over! "~/e/to")
    (check-equal? '("to") (targets))
    (check-equal? '() (questions-of (lambda () (test-user:release-button! #f) (file-tree-test:quiet!))))
    (check (files-test:exists? "~/e/a.txt"))))

(test "a view that comes to show another tree during a drag takes no drop"
  (press-row! "~/e/a.txt")
  (move-over! "~/e/to")
  (check-equal? '("to") (targets))
  (make! "~/another/into/" "~/another/o.txt")
  (file-tree-test:plant! "Another" '("~/another") '("~/another/into" "~/another/o.txt"))
  (test-user:move-pointer! (+ (file-tree-test:label-start (file-tree:buffer "Another") "~/another/into") 1))
  (check-equal? '(() ()) (list (targets) (questions-of (lambda () (file-tree-test:messages (lambda () (test-user:release-button! #f))))))))
