#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (ask) (kill-ring) (buffers) (views) (layout) (files) (ui) (file-operations) (file-watch) (file-tree)
        (files-test) (files-test trash) (file-tree-test))

(define make! file-tree-test:make!)
(define wait-shown file-tree-test:wait-shown)
(define go! file-tree-test:go!)
(define press! file-tree-test:press!)
(define at file-tree-test:at)
(define marked file-tree-test:marked)
(define messages file-tree-test:messages)
(define plant! file-tree-test:plant!)

(options:set! file-operations:deletion-confirmer (files-test:answer #t) ask:yes-or-no-reader (files-test:answer #t))

(define (answer-name! path) (options:set! ask:file-name-reader (files-test:answer path)))

;; A deletion pauses for jobs between its questions, and ends by saying
;; what it did.
(define (asked-by keys)
  (files-test:questions)
  (files-test:take-said!)
  (press! keys)
  (test-runner:wait-until (lambda () (pair? (files-test:take-said!))))
  (files-test:questions))

(make! "~/d2/" "~/d/dir/in.txt" "~/d/dir/also.txt" "~/d/a.txt" "~/d/b.txt" "~/d/c.txt" "~/d/e.txt" "~/d/f.txt")

(test "D acts on the row at point, on a count of rows, or on the marked ones, and point goes to the row that took the place"
  (let ([b (plant! "Delete" '("~/d") '("~/d/dir" "~/d/a.txt" "~/d/b.txt" "~/d/c.txt" "~/d/e.txt" "~/d/f.txt"))])
    (go! "~/d/a.txt")
    (check-equal? '("Trash a.txt? ") (asked-by "D"))
    (wait-shown b '("~/d/dir" "~/d/b.txt" "~/d/c.txt" "~/d/e.txt" "~/d/f.txt"))
    (check-equal? "~/d/b.txt" (at))
    (check-equal? '("Trash [next 2 files]? ") (asked-by "C-u 2 D"))
    (wait-shown b '("~/d/dir" "~/d/e.txt" "~/d/f.txt"))
    (file-tree-test:open! b "~/d/dir" '("~/d/dir" "~/d/dir/also.txt" "~/d/dir/in.txt" "~/d/e.txt" "~/d/f.txt"))
    (go! "~/d/dir")
    (press! "m m")
    (check-equal? '("~/d/dir" "~/d/dir/also.txt") (marked b #\*))
    (go! "~/d/f.txt")
    (press! "m")
    (check-equal? '("Trash * [2 files]? " "Recursively trash dir? ") (asked-by "D"))
    (wait-shown b '("~/d/e.txt"))))

(test "a root is refused, alone, and left out among others"
  (let ([b (plant! "Roots" '("~/d" "~/d2") '("~/d" "~/d/e.txt" "~/d2"))])
    (go! "~/d")
    (for-each
      (lambda (keys) (check-equal? '("Cannot operate on a root folder") (messages (lambda () (press! keys)))))
      '("D" "S-<delete>" "R" "C" "w" "d"))
    (check-equal? '("~/d" "~/d/e.txt" "~/d2") (file-tree-test:shown b))
    (make! "~/d/g.txt" "~/d/h.txt")
    (wait-shown b '("~/d" "~/d/e.txt" "~/d/g.txt" "~/d/h.txt" "~/d2"))
    (check-equal? '("Trash [next 2 files]? ") (begin (options:set! file-operations:deletion-confirmer (files-test:answer #f)) (asked-by "C-u 3 D")))
    (options:set! file-operations:deletion-confirmer (files-test:answer #t))))

(test "the row that stands for an empty root is refused, and + makes a file in the root"
  (make! "~/empty/")
  (let ([b (plant! "Empty" '("~/empty") '("~/empty"))] [asked #f])
    (check-equal? '("No files") (file-tree-test:labels b))
    (for-each
      (lambda (keys) (check-equal? '("Cannot operate on a root folder") (messages (lambda () (press! keys)))))
      '("D" "S-<delete>" "R" "C" "w" "d" "C-w" "M-w"))
    (options:set! ask:file-name-reader (lambda (question folder) (set! asked (list question (files:abbreviated-path folder))) "~/empty/dir"))
    (press! "+")
    (wait-shown b '("~/empty/dir"))
    (check-equal? '(("Create folder: " "~/empty/") "~/empty/dir") (list asked (at)))
    (file-tree-test:delete! "~/empty/dir")
    (wait-shown b '("~/empty"))
    (check-equal? '("No files") (file-tree-test:labels b))))

(make! "~/x/one/i.txt" "~/x/a" "~/x/b" "~/x/c")

(test "d flags rows, by count and in the region, x deletes them, and a folder flagged with a file in it is one"
  (let ([b (plant! "Flags" '("~/x") '("~/x/one" "~/x/a" "~/x/b" "~/x/c"))])
    (check-equal? '("(No deletions requested)") (begin (files-test:take-said!) (press! "x") (files-test:take-said!)))
    (go! "~/x/a")
    (press! "C-u 2 d")
    (check-equal? '(("~/x/a" "~/x/b") "~/x/c") (list (marked b #\D) (at)))
    (press! "C-u - d")
    (check-equal? '(("~/x/a" "~/x/b") "~/x/b") (list (marked b #\D) (at)))
    (press! "U")
    (go! "~/x/one")
    (press! "TAB")
    (wait-shown b '("~/x/one" "~/x/one/i.txt" "~/x/a" "~/x/b" "~/x/c"))
    (press! "C-SPC n n n d")
    (check-equal? '(("~/x/one" "~/x/one/i.txt" "~/x/a") #f) (list (marked b #\D) (views:mark (file-tree-test:view))))
    (check-equal? '("Trash D [2 files]? " "Recursively trash one? ") (asked-by "x"))
    (wait-shown b '("~/x/b" "~/x/c"))))

(make! "~/r/open/deep/x.txt" "~/r/open/y.txt" "~/r/shut/" "~/r/z.txt")

(test "R keeps what is open, marked and at point under the new names, and point is on what landed"
  (let ([b (plant! "Rename" '("~/r") '("~/r/open" "~/r/shut" "~/r/z.txt"))])
    (file-tree-test:open! b "~/r/open" '("~/r/open" "~/r/open/deep" "~/r/open/y.txt" "~/r/shut" "~/r/z.txt"))
    (file-tree-test:open! b "~/r/open/deep" '("~/r/open" "~/r/open/deep" "~/r/open/deep/x.txt" "~/r/open/y.txt" "~/r/shut" "~/r/z.txt"))
    (ui:set-tree-mark! b (files-test:expand "~/r/open/y.txt") #\D)
    (go! "~/r/open")
    (answer-name! "~/r/renamed")
    (press! "R")
    (wait-shown b '("~/r/renamed" "~/r/renamed/deep" "~/r/renamed/deep/x.txt" "~/r/renamed/y.txt" "~/r/shut" "~/r/z.txt"))
    (check-equal? '("~/r/renamed" ("~/r/renamed/y.txt")) (list (at) (marked b #\D)))
    (make! "~/r/renamed/late.txt")
    (wait-shown b '("~/r/renamed" "~/r/renamed/deep" "~/r/renamed/deep/x.txt" "~/r/renamed/late.txt" "~/r/renamed/y.txt" "~/r/shut" "~/r/z.txt"))
    (go! "~/r/z.txt")
    (answer-name! "~/r/shut/")
    (press! "R")
    ;; The row has its new name before its folder opens.
    (test-runner:wait-for-value '("~/r/renamed" "~/r/renamed/deep" "~/r/shut") (lambda () (file-tree-test:open-folders b)))
    (file-tree-test:wait-at "~/r/shut/z.txt")))

(test "a rename by another command carries marks and open folders too"
  (let ([b (file-tree:buffer "Rename")])
    (files:rename-file (files-test:expand "~/r/renamed") (files-test:expand "~/r/again"))
    (wait-shown b '("~/r/again" "~/r/again/deep" "~/r/again/deep/x.txt" "~/r/again/late.txt" "~/r/again/y.txt" "~/r/shut" "~/r/shut/z.txt"))
    (check-equal? '("~/r/again/y.txt") (marked b #\D))))

(make! "~/linked/in/k.txt" "~/via/v.txt")
(files-test:symlink! "~/linked" "~/via/link")

(test "under a link to a folder a rename keeps open folders and marks, and point lands under the link"
  (let ([b (plant! "Via" '("~/via") '("~/via/link" "~/via/v.txt"))])
    (file-tree-test:open! b "~/via/link" '("~/via/link" "~/via/link/in" "~/via/v.txt"))
    (file-tree-test:open! b "~/via/link/in" '("~/via/link" "~/via/link/in" "~/via/link/in/k.txt" "~/via/v.txt"))
    (ui:set-tree-mark! b (files-test:expand "~/via/link/in/k.txt") #\D)
    (go! "~/via/link/in")
    (answer-name! "~/via/link/out")
    (press! "R")
    (wait-shown b '("~/via/link" "~/via/link/out" "~/via/link/out/k.txt" "~/via/v.txt"))
    (check-equal? '("~/via/link/out" ("~/via/link/out/k.txt")) (list (at) (marked b #\D)))))

(test "after a folder that holds the link is renamed, renames in the linked folder still keep them"
  (let ([b (file-tree:buffer "Via")])
    (make! "~/p/dir/" "~/linked/in/i.txt" "~/linked/l.txt")
    (files-test:symlink! "~/linked" "~/p/dir/link")
    (buffers:with-buffer b (options:set-local! file-tree:roots '("~/p")))
    (wait-shown b '("~/p/dir"))
    (file-tree-test:open! b "~/p/dir" '("~/p/dir" "~/p/dir/link"))
    (ui:expand-tree-row! b (files-test:expand "~/p/dir/link"))
    (ui:expand-tree-row! b (files-test:expand "~/p/dir/link/in"))
    (files:rename-file (files-test:expand "~/p/dir") (files-test:expand "~/p/new"))
    (make! "~/p/late.txt")
    (wait-shown b '("~/p/new" "~/p/new/link" "~/p/new/link/in" "~/p/new/link/in/i.txt" "~/p/new/link/out" "~/p/new/link/l.txt" "~/p/late.txt"))
    (ui:set-tree-mark! b (files-test:expand "~/p/new/link/l.txt") #\D)
    (files:rename-file (files-test:expand "~/linked/l.txt") (files-test:expand "~/linked/m.txt"))
    (files:rename-file (files-test:expand "~/linked/in") (files-test:expand "~/linked/zoo"))
    (make! "~/linked/last.txt")
    (wait-shown b '("~/p/new" "~/p/new/link" "~/p/new/link/out" "~/p/new/link/zoo" "~/p/new/link/zoo/i.txt" "~/p/new/link/last.txt" "~/p/new/link/m.txt" "~/p/late.txt"))
    (check-equal? '("~/p/new/link/m.txt") (marked b #\D))))

(make! "~/far/f.txt" "~/near/")
(files-test:symlink! "~/far" "~/near/link")

(test "an operation in a linked folder shows under the link where the system refuses watches"
  (define (refuse next path handler) (next (files-test:expand "~/nowhere/at/all") handler))
  (advice-add! file-watch:watch! refuse)
  (let ([b (plant! "Near" '("~/near") '("~/near/link"))])
    (file-tree-test:open! b "~/near/link" '("~/near/link" "~/near/link/f.txt"))
    (file-operations:make-file (files-test:expand "~/far/g.txt"))
    (wait-shown b '("~/near/link" "~/near/link/f.txt" "~/near/link/g.txt")))
  (advice-remove! file-watch:watch! refuse))

(make! "~/c/to/" "~/c/a.txt" "~/c/b.txt")

(test "C copies the marked files into a folder, opens it and puts point on the last"
  (let ([b (plant! "Copy" '("~/c") '("~/c/to" "~/c/a.txt" "~/c/b.txt"))])
    (go! "~/c/a.txt")
    (press! "m m")
    (answer-name! "~/c/to")
    (press! "C")
    (wait-shown b '("~/c/to" "~/c/to/a.txt" "~/c/to/b.txt" "~/c/a.txt" "~/c/b.txt"))
    (check-equal? "~/c/to/b.txt" (at))
    (press! "U")
    (go! "~/c/to/a.txt")
    (press! "w")
    (check-equal? "a.txt" (kill-ring:text (kill-ring:current)))))

(test "+ and c f ask in the folder at point, and point goes to what was made, its new folders opened"
  (let ([b (file-tree:buffer "Copy")] [asked-in #f])
    (define (reading path) (options:set! ask:file-name-reader (lambda (question . rest) (set! asked-in (files:abbreviated-path (car rest))) path)))
    (go! "~/c/to")
    (reading "~/c/to/new")
    (press! "+")
    (file-tree-test:wait-at "~/c/to/new")
    (check-equal? "~/c/to/" asked-in)
    (go! "~/c/to/a.txt")
    (reading "~/c/to/x/y/f.txt")
    (press! "c f")
    (file-tree-test:wait-at "~/c/to/x/y/f.txt")
    (check-equal? "~/c/to/" asked-in)
    (check-equal? '("~/c/to" "~/c/to/x" "~/c/to/x/y") (file-tree-test:open-folders b))))

(test "D moves to the trash and S-<delete> deletes outright, each on the row at point"
  (make! "~/s/kept.txt" "~/s/lost.txt")
  (let ([b (plant! "Outright" '("~/s") '("~/s/kept.txt" "~/s/lost.txt"))])
    (go! "~/s/kept.txt")
    (check-equal? '("Trash kept.txt? ") (asked-by "D"))
    (go! "~/s/lost.txt")
    (check-equal? '("Delete lost.txt permanently? ") (asked-by "S-<delete>"))
    (wait-shown b '("~/s"))
    (check-equal? '(#t #f) (map files-test/trash:holds? '("kept.txt" "lost.txt")))))
