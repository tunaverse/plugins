#!tuna
(import (tuna) (test) (test-runner) (options) (views) (layout) (buffers) (files) (files-test) (ui) (jobs) (git) (git-mode) (file-operations)
        (file-tree) (file-tree-test) (git-file-tree) (git-file-tree-test) (git-test repositories))

(define git! git-test/repositories:git!)
(define write! git-test/repositories:write-file!)
(define wait-lettered git-file-tree-test:wait-lettered)
(define repository! git-file-tree-test:repository!)
(define expand files-test:expand)

(define away (buffers:make "*away*" ""))

(define (while-away b change!)
  (views:set-buffer! (layout:selected-view) away)
  (test-runner:wait-until (lambda () (not (views:drawn? b))))
  (change!)
  (file-tree-test:quiet!)
  (git-file-tree-test:forget-runs!)
  (views:set-buffer! (layout:selected-view) b))

(repository! "q" "a.txt" "sub/x.txt" "other/y.txt")
(repository! "r" "a.txt")

(define both (file-tree-test:plant! "Both" '("~/q" "~/r") '("~/q" "~/q/other" "~/q/sub" "~/q/a.txt" "~/r" "~/r/a.txt")))
(ui:collapse-tree-row! both (expand "~/r"))
(wait-lettered '("q" "other" "sub" "a.txt" "r"))

(test "a closed top folder shows a file saved in it while no view drew the tree"
  (while-away both
    (lambda ()
      (let ([file (files:visit (expand "~/r/a.txt"))])
        (buffers:insert! file 1 "more")
        (files:save-buffer file))))
  (wait-lettered '("q" "other" "sub" "a.txt" "r M")))

(test "a tree of closed top folders alone shows a commit made while no view drew it"
  (repository! "alone" "a.txt")
  (repository! "beside" "b.txt")
  (write! "alone/a.txt" "changed\n")
  (let ([b (file-tree-test:plant! "Alone" '("~/alone" "~/beside") '("~/alone" "~/alone/a.txt" "~/beside" "~/beside/b.txt"))])
    (ui:collapse-tree-row! b (expand "~/alone"))
    (ui:collapse-tree-row! b (expand "~/beside"))
    (wait-lettered '("alone M" "beside"))
    (while-away b (lambda () (git-mode:run (git:find-repository (expand "~/alone")) '("commit" "-qam" "all"))))
    (wait-lettered '("alone" "beside"))))

(test "a save shows though the tree was hidden while it was looked for which repository holds what, and drawn again"
  (let ([b (file-tree:buffer "Alone")] [held '()] [file (files:visit (expand "~/alone/a.txt"))])
    (define (hold next worker input)
      (when (and (pair? input) (list? (car input))) (suspend (lambda (resume) (set! held (cons resume held)))))
      (next worker input))
    (advice-add! jobs:call hold)
    (buffers:insert! file 1 "more")
    (files:save-buffer file)
    (test-runner:wait-until (lambda () (pair? held)))
    (advice-remove! jobs:call hold)
    (while-away b (lambda () (for-each (lambda (resume) (resume void)) held)))
    (wait-lettered '("alone M" "beside"))))

(test "a tree drawn again after nothing changed runs no git status for its closed top folders"
  (let ([b (file-tree:buffer "Alone")])
    (while-away b void)
    (test-runner:wait-until (lambda () (views:drawn? b)))
    (file-tree-test:quiet!)
    (check-equal? '() (git-file-tree-test:runs "status"))))

(test "g reads the state of a closed top folder again"
  (views:set-buffer! (layout:selected-view) both)
  (wait-lettered '("q" "other" "sub" "a.txt" "r M"))
  (git! "r" "commit" "-qam" "all")
  (file-tree-test:press! "g")
  (wait-lettered '("q" "other" "sub" "a.txt" "r")))

(test "a file made, copied, renamed and deleted in Tuna shows in the closed folders that hold it"
  (file-operations:make-file (expand "~/q/sub/new.txt"))
  (wait-lettered '("q U" "other" "sub U" "a.txt" "r"))
  (file-operations:copy-file (expand "~/q/sub/new.txt") (expand "~/q/other/new.txt"))
  (wait-lettered '("q U" "other U" "sub U" "a.txt" "r"))
  (file-operations:rename-file (expand "~/q/sub/new.txt") (expand "~/r/new.txt"))
  (wait-lettered '("q U" "other U" "sub" "a.txt" "r U"))
  (options:set! file-operations:deletion-confirmer (lambda (question) #t))
  (file-operations:delete-file (expand "~/q/other/new.txt") #f)
  (wait-lettered '("q" "other" "sub" "a.txt" "r U")))
