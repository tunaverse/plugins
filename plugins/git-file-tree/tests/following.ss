#!tuna
(import (tuna) (test) (test-runner) (options) (views) (layout) (layout-split) (buffers) (editing) (files) (files-test) (ui) (jobs) (git) (git-mode)
        (file-tree) (file-tree-test) (git-file-tree) (git-file-tree-test) (git-test repositories))

(define git! git-test/repositories:git!)
(define write! git-test/repositories:write-file!)
(define wait-lettered git-file-tree-test:wait-lettered)
(define expand files-test:expand)

(git-file-tree-test:repository! "r" "a.txt" "src/in/x.txt" "src/y.txt")

(define user (layout:selected-view))
(views:set-buffer! user (buffers:make "*elsewhere*" ""))
(define side (layout-split:split-view! user (layout-split:direction row)))
(define b (file-tree:buffer "Following"))
(buffers:with-buffer b (options:set-local! file-tree:roots '("~/r") file-tree:follow? #f))
(views:set-buffer! side b)
(wait-lettered '("src" "a.txt"))

(define repo (git:find-repository (expand "~/r")))

(define (save! path text)
  (let ([file (files:visit (expand path))])
    (buffers:with-buffer file
      (buffers:insert! file 1 text)
      (files:save-buffer file))))

(test "a save shows, in the folder above the file while that is closed"
  (save! "~/r/src/in/x.txt" "more ")
  (wait-lettered '("src M" "a.txt")))

(test "a git command shows: a file staged, a commit, a checkout"
  (write! "r/new.txt" "new\n")
  (wait-lettered '("src M" "a.txt" "new.txt U"))
  (git-mode:run repo '("add" "new.txt"))
  (wait-lettered '("src M" "a.txt" "new.txt A"))
  (git-mode:run repo '("commit" "-qam" "more"))
  (wait-lettered '("src" "a.txt" "new.txt"))
  (save! "~/r/src/in/x.txt" "again ")
  (wait-lettered '("src M" "a.txt" "new.txt"))
  (git-mode:run repo '("checkout" "--" "src"))
  (wait-lettered '("src" "a.txt" "new.txt")))

(test "a stage, a commit and a checkout made by another program show, though no file in the tree changes"
  (write! "r/a.txt" "changed\n")
  (write! "r/later.txt" "later\n")
  (wait-lettered '("src" "a.txt M" "later.txt U" "new.txt"))
  (git! "r" "add" "later.txt")
  (wait-lettered '("src" "a.txt M" "later.txt A" "new.txt"))
  (git! "r" "commit" "-qam" "outside")
  (wait-lettered '("src" "a.txt" "later.txt" "new.txt"))
  (git! "r" "reset" "-q" "--soft" "HEAD~1")
  (wait-lettered '("src" "a.txt M" "later.txt A" "new.txt"))
  (git! "r" "reset" "-q" "--hard")
  (wait-lettered '("src" "a.txt" "new.txt")))

(test "a file changed, made and put back by another program in an open folder shows"
  (write! "r/a.txt" "changed\n")
  (wait-lettered '("src" "a.txt M" "new.txt"))
  (write! "r/other.txt" "other\n")
  (wait-lettered '("src" "a.txt M" "new.txt" "other.txt U"))
  (delete-file (expand "~/r/other.txt"))
  (git! "r" "checkout" "-q" "--" "a.txt")
  (wait-lettered '("src" "a.txt" "new.txt")))

(test "a file changed by another program while its folder was closed shows once the folder is opened"
  (write! "r/src/y.txt" "changed\n")
  (ui:expand-tree-row! b (expand "~/r/src"))
  (wait-lettered '("src M" "in" "y.txt M" "a.txt" "new.txt")))

(test "a folder just opened shows its names coloured at once, before it is known which repository holds it; a save meanwhile is not lost"
  (let ([held '()])
    (define (hold next worker input)
      (when (list? (car input)) (suspend (lambda (resume) (set! held (cons resume held)))))
      (next worker input))
    (ui:collapse-tree-row! b (expand "~/r/src"))
    (file-tree-test:quiet!)
    (advice-add! jobs:call hold)
    (ui:expand-tree-row! b (expand "~/r/src"))
    (test-runner:wait-until (lambda () (pair? held)))
    (wait-lettered '("src M" "in" "y.txt M" "a.txt" "new.txt"))
    (save! "~/r/a.txt" "more ")
    (advice-remove! jobs:call hold)
    (for-each (lambda (resume) (resume void)) held)
    (wait-lettered '("src M" "in" "y.txt M" "a.txt M" "new.txt"))))

(test "a folder renamed in Tuna keeps what is in it coloured"
  (files:rename-file (expand "~/r/src") (expand "~/r/lib"))
  (wait-lettered '("lib U" "in U" "y.txt U" "a.txt M" "new.txt")))

;; The folder saved in is closed, so no watch asks for a run of its own.
(test "saves while git runs are one more run of it"
  (let ([held '()] [holding? #t] [started 0] [ended 0])
    (define (hold next repository folder)
      (set! started (+ started 1))
      (when holding? (suspend (lambda (resume) (set! held (cons resume held)))))
      (let ([states (next repository folder)])
        (set! ended (+ ended 1))
        states))
    (advice-add! git:path-states hold)
    (save! "~/r/lib/in/x.txt" "1")
    (test-runner:wait-until (lambda () (= started 1)))
    (for-each (lambda (i) (save! "~/r/lib/in/x.txt" "1")) (iota 10))
    (file-tree-test:quiet!)
    (check-equal? 1 started)
    (set! holding? #f)
    (for-each (lambda (resume) (resume void)) held)
    (test-runner:wait-until (lambda () (= ended 2)))
    (file-tree-test:quiet!)
    (check-equal? 2 started)))
