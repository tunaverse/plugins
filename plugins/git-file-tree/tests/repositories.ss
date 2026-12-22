(import (tuna) (test) (test-runner) (options) (views) (layout) (buffers) (files) (files-test) (ui) (git) (git-mode)
        (file-tree) (file-tree-test) (git-file-tree) (git-file-tree-test) (git-test repositories))

(define git! git-test/repositories:git!)
(define write! git-test/repositories:write-file!)
(define wait-lettered git-file-tree-test:wait-lettered)
(define repository! git-file-tree-test:repository!)
(define expand files-test:expand)
(define (open! b path) (ui:expand-tree-row! b (expand path)))
(define (runs) (git-file-tree-test:runs "status"))
(define forget-runs! git-file-tree-test:forget-runs!)

(repository! "one" "a.txt")
(repository! "two" "a.txt")
(write! "one/a.txt" "changed\n")
(write! "two/b.txt" "new\n")

(test "two roots in two repositories each show their own states, and a save asks git about its own alone"
  (file-tree-test:plant! "Two" '("~/one" "~/two") '("~/one" "~/one/a.txt" "~/two" "~/two/a.txt" "~/two/b.txt"))
  (wait-lettered '("one M" "a.txt M" "two U" "a.txt" "b.txt U"))
  (forget-runs!)
  (let ([file (files:visit (expand "~/two/a.txt"))])
    (buffers:insert! file 1 "more")
    (files:save-buffer file))
  (wait-lettered '("one M" "a.txt M" "two M" "a.txt M" "b.txt U"))
  (let ([asked (runs)])
    (check-equal? '(#t #f) (list (and (member "~/two/" asked) #t) (and (member "~/one/" asked) #t)))))

(test "a root closed as the tree is first shown has its state"
  (let ([b (file-tree:buffer "Two")])
    (ui:collapse-tree-row! b (expand "~/two"))
    (ui:collapse-tree-row! b (expand "~/one"))
    (wait-lettered '("one M" "two M"))))

(repository! "outer" "a.txt")
(repository! "outer/inner" "i.txt")
(git! "outer" "-c" "protocol.file.allow=always" "submodule" "--quiet" "add" "../one" "sub")
(git! "outer" "commit" "-qm" "sub")
(git! "outer" "worktree" "add" "-q" "../tree" "-b" "tree")
(write! "outer/inner/i.txt" "changed\n")
(write! "tree/w.txt" "new\n")

(define outer
  (file-tree-test:plant! "Nested" '("~/outer" "~/tree")
    '("~/outer" "~/outer/inner" "~/outer/sub" "~/outer/.gitmodules" "~/outer/a.txt" "~/tree" "~/tree/sub" "~/tree/.gitmodules" "~/tree/a.txt" "~/tree/w.txt")))

(test "a repository inside a repository, a submodule and a worktree each show their own states, and the repository around them its own of them"
  (open! outer "~/outer/inner")
  (open! outer "~/outer/sub")
  (wait-lettered '("outer U" "inner U" "i.txt M" "sub" "a.txt" ".gitmodules" "a.txt" "tree U" "sub" ".gitmodules" "a.txt" "w.txt U"))
  (write! "outer/sub/a.txt" "changed\n")
  (wait-lettered '("outer M" "inner U" "i.txt M" "sub M" "a.txt M" ".gitmodules" "a.txt" "tree U" "sub" ".gitmodules" "a.txt" "w.txt U")))

(define with-sub-closed '("outer M" "inner U" "i.txt M" "sub M" ".gitmodules" "a.txt" "tree U" "sub" ".gitmodules" "a.txt" "w.txt U"))

;; Neither command touches a file, so no watch tells of it.
(test "a command in a submodule tells the repository around it, and one in that repository tells the submodule"
  (let ([sub (git:find-repository (expand "~/outer/sub"))])
    (git! "outer/sub" "config" "user.name" "Tuna")
    (git! "outer/sub" "config" "user.email" "tuna@example.org")
    (git-mode:run sub '("checkout" "--" "a.txt"))
    (wait-lettered (append '("outer U" "inner U" "i.txt M" "sub" "a.txt") (list-tail with-sub-closed 4)))
    (ui:collapse-tree-row! outer (expand "~/outer/sub"))
    (git-mode:run sub '("commit" "-q" "--allow-empty" "-m" "empty"))
    (wait-lettered with-sub-closed)
    (open! outer "~/outer/sub")
    (write! "outer/sub/new.txt" "new\n")
    (git-mode:run sub '("add" "new.txt"))
    (wait-lettered (append (list-head with-sub-closed 4) '("a.txt" "new.txt A") (list-tail with-sub-closed 4)))
    (git-mode:run (git:find-repository (expand "~/outer")) '("submodule" "--quiet" "foreach" "git reset -q"))
    (wait-lettered (append (list-head with-sub-closed 4) '("a.txt" "new.txt U") (list-tail with-sub-closed 4)))))

(test "a link to a folder of another repository opens to that repository's states"
  (files-test:symlink! "~/two" "~/outer/link")
  (wait-lettered '("outer M" "inner U" "i.txt M" "link U" "sub M" "a.txt" "new.txt U" ".gitmodules" "a.txt" "tree U" "sub" ".gitmodules" "a.txt" "w.txt U"))
  (open! outer "~/outer/link")
  (wait-lettered '("outer M" "inner U" "i.txt M" "link U" "a.txt M" "b.txt U" "sub M" "a.txt" "new.txt U" ".gitmodules" "a.txt" "tree U" "sub" ".gitmodules" "a.txt" "w.txt U")))

(test "a root in no repository shows no state, though its folders are read again, and runs git no more than once"
  (write! "plain/dir/x.txt" "x\n")
  (forget-runs!)
  (let ([b (file-tree-test:plant! "Plain" '("~/plain") '("~/plain" "~/plain/dir"))])
    (open! b "~/plain/dir")
    (write! "plain/dir/y.txt" "y\n")
    (wait-lettered '("plain" "dir" "x.txt" "y.txt"))
    (file-tree-test:press! "g")
    (wait-lettered '("plain" "dir" "x.txt" "y.txt"))
    (check (<= (length (git-file-tree-test:runs "rev-parse")) 1))
    (check-equal? '() (runs))))

(test "a folder made a repository, by Tuna or another program, shows its states, below it too, and a repository no more is plain"
  (git:init (expand "~/plain"))
  (wait-lettered '("plain U" "dir U" "x.txt U" "y.txt U"))
  (git! "plain/dir" "init" "-q")
  (git! "plain/dir" "add" "x.txt")
  (write! "plain/dir/y.txt" "more\n")
  (wait-lettered '("plain U" "dir U" "x.txt A" "y.txt U"))
  (file-tree-test:delete! "~/plain/dir/.git")
  (wait-lettered '("plain U" "dir U" "x.txt U" "y.txt U"))
  (file-tree-test:delete! "~/plain/.git")
  (wait-lettered '("plain" "dir" "x.txt" "y.txt")))

(test "a folder holding an empty .git, as a clone cut short leaves, is a folder like any other until it is a repository"
  (file-tree-test:make! "~/two/part/.git/" "~/two/part/x.txt")
  (let ([b (file-tree-test:plant! "Partial" '("~/two/part") '("~/two/part" "~/two/part/x.txt"))])
    (wait-lettered '("part U" "x.txt U"))
    (git! "two/part" "init" "-q")
    (git! "two/part" "add" "x.txt")
    (write! "two/part/y.txt" "y\n")
    (wait-lettered '("part A" "x.txt A" "y.txt U"))))

(test "a repository that left the tree is asked again when it comes back, since a commit made meanwhile touches no file"
  (let ([b (file-tree:buffer "Two")])
    (define (root! path) (buffers:with-buffer b (options:set-local! file-tree:roots (list path))))
    (views:set-buffer! (layout:selected-view) b)
    (write! "one/d/x.txt" "x\n")
    (root! "~/one/d")
    (wait-lettered '("d U" "x.txt U"))
    (root! "~/tree")
    (wait-lettered '("tree U" "sub" ".gitmodules" "a.txt" "w.txt U"))
    (git! "one" "add" ".")
    (git! "one" "commit" "-qm" "all")
    (root! "~/one/d")
    (wait-lettered '("d" "x.txt"))))
