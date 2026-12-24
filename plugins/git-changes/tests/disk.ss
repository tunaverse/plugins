#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (views) (file-watch) (git) (git-mode) (git-changes) (git-status-test) (git-test repositories)
        (git-changes-test))

(define git! git-changes-test:git!)
(define edit! git-changes-test:edit!)
(define write! git-changes-test:write!)
(define groups git-changes-test:groups)
(define path git-changes-test:path)
(define settle! git-changes-test:settle!)

;; Handlers run in the order of the changes, so once a change made after
;; the others is told of, so are they.
(define (told!)
  (let* ([seen #f] [w (file-watch:watch! (path "mark") (lambda (entry kind) (set! seen #t)))])
    (write! "mark" "x\n")
    (test-runner:wait-until (lambda () seen))
    (file-watch:unwatch! w)
    (settle!)))

(define (reads-of change!)
  (told!)
  (let ([before (git-changes-test:reads)])
    (change!)
    (told!)
    (- (git-changes-test:reads) before)))

(git-changes-test:init! "shop" "a.txt" "b.txt" "src/in.txt" "clean/c.txt")
(edit! "shop/a.txt")
(git-changes-test:visit! "shop/b.txt")
(git-changes-test:show!)

(test "a stage, a commit and a new branch made outside Tuna show by themselves, each after one read"
  (check-equal? '(1 (("Staged" "a.txt"))) (let ([n (reads-of (lambda () (git! "shop" "add" "a.txt")))]) (list n (groups))))
  (check-equal? '(1 (("No changes"))) (let ([n (reads-of (lambda () (git! "shop" "commit" "-qm" "outside")))]) (list n (groups))))
  (check-equal? 1 (reads-of (lambda () (git! "shop" "checkout" "-q" "-b" "topic"))))
  (check-equal? "topic" (git:status-branch (git:status (git-changes-test:repository)))))

(test "reading wakes no watch"
  (check-equal? 1 (reads-of (lambda () (git-changes-test:press! "g"))))
  (check-equal? 0 (reads-of void)))

(test "a write to a file beside a listed one shows, and so does one that makes or deletes a file there"
  (edit! "shop/a.txt")
  (edit! "shop/src/in.txt")
  (git-changes-test:press! "g")
  (check-equal? 1 (reads-of (lambda () (edit! "shop/b.txt"))))
  (check-equal? '(("Changes" "a.txt" "b.txt" "in.txt")) (groups))
  (check-equal? 1 (reads-of (lambda () (write! "shop/src/new.txt" "x\n"))))
  (check-equal? 1 (reads-of (lambda () (delete-file (path "shop/b.txt")))))
  (check-equal? '(("Changes" "a.txt" "b.txt" "in.txt") ("Untracked" "new.txt")) (groups)))

(test "a merge begun and ended outside Tuna shows"
  (git-test/repositories:conflict! "conflict")
  (git-changes-test:visit! "conflict/f.txt")
  (check-equal? '(("Merge" "f.txt")) (groups))
  (told!)
  (git! "conflict" "merge" "--abort")
  (told!)
  (check-equal? '(("No changes")) (groups)))

(test "a save and a command of Tuna's own are read once, not again when the disk tells of them"
  (git-changes-test:visit! "shop/clean/c.txt")
  (check-equal? 1 (reads-of (lambda () (test-user:type! "typed") (git-changes-test:press! "C-x C-s"))))
  (check-equal? 1 (reads-of (lambda () (git-mode:run (git-changes-test:repository) '("add" "clean/c.txt")))))
  (git! "shop" "reset" "-q")
  (git! "shop" "checkout" "-q" "clean/c.txt"))

(test "a worktree, whose git folder is a file, is followed too"
  (git! "shop" "worktree" "add" "-q" "../tree" "-b" "side")
  (git-changes-test:visit! "tree/a.txt")
  (check-equal? '(("No changes")) (groups))
  (edit! "tree/a.txt")
  (check-equal? 1 (reads-of (lambda () (git! "tree" "add" "a.txt"))))
  (check-equal? '(("Staged" "a.txt")) (groups))
  (check-equal? 1 (reads-of (lambda () (git! "tree" "commit" "-qm" "side"))))
  (check-equal? 1 (reads-of (lambda () (git! "tree" "update-ref" "refs/heads/side" "HEAD~1"))))
  (check-equal? '(("Staged" "a.txt")) (groups)))

(test "a push made outside Tuna shows in the header"
  (git-changes-test:init-with-remote! "remote" "a.txt")
  (git-changes-test:commit! "remote" "a.txt")
  (git-changes-test:visit! "remote/a.txt")
  (check-equal? 1 (git:status-ahead (git:status (git-changes-test:repository))))
  (check-equal? 1 (reads-of (lambda () (git! "remote" "push" "-q")))))

(test "a watch the system refuses leaves g working"
  (advice-add! file-watch:watch! (lambda (next path handler) (next (string-append path "/missing/entry") handler)))
  (git-changes-test:init! "unwatched" "a.txt")
  (git-changes-test:visit! "unwatched/a.txt")
  (edit! "unwatched/a.txt")
  (check-equal? '(("No changes")) (groups))
  (git-changes-test:show!)
  (git-changes-test:press! "g")
  (check-equal? '(("Changes" "a.txt")) (groups)))
