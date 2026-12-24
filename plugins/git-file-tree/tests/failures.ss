#!tuna
(import (tuna) (test) (test-runner) (options) (views) (layout) (buffers) (files) (files-test) (ui) (git)
        (file-tree) (file-tree-test) (git-file-tree) (git-file-tree-test) (git-test repositories))

(define write! git-test/repositories:write-file!)
(define wait-lettered git-file-tree-test:wait-lettered)
(define messages file-tree-test:messages)

(define (press-g-thrice) (file-tree-test:press! "g") (file-tree-test:press! "g") (file-tree-test:press! "g"))

(git-file-tree-test:repository! "r" "a.txt")
(git-file-tree-test:repository! "s" "a.txt")
(write! "r/a.txt" "changed\n")
(write! "s/a.txt" "changed\n")

(define shown '("r M" "a.txt M" "s M" "a.txt M"))
(define plain '("r" "a.txt" "s" "a.txt"))

(define b (file-tree-test:plant! "Failures" '("~/r" "~/s") '("~/r" "~/r/a.txt" "~/s" "~/s/a.txt")))
(wait-lettered shown)

(test "a git that is not installed leaves the tree plain with one message, each time it goes, and the states come back with it"
  (define (without-git) (options:set! git:program "no-such-git") (press-g-thrice) (wait-lettered plain))
  (check-equal? 1 (length (messages without-git)))
  (options:set! git:program "git")
  (check-equal? '() (messages (lambda () (file-tree-test:press! "g") (wait-lettered shown))))
  (check-equal? 1 (length (messages without-git)))
  (options:set! git:program "git")
  (file-tree-test:press! "g")
  (wait-lettered shown))

(test "a git that fails leaves its repository plain with one message, and the other as it was"
  (check-equal? 1
    (length (messages (lambda ()
                        (files-test:write-text! "~/r/.git/index" "nonsense")
                        (press-g-thrice)
                        (wait-lettered '("r" "a.txt" "s M" "a.txt M"))))))
  (delete-file (files-test:expand "~/r/.git/index"))
  (git-test/repositories:git! "r" "reset" "-q")
  (file-tree-test:press! "g")
  (wait-lettered shown))

(test "a repository deleted while git reads it says nothing"
  (let ([held '()])
    (define (hold next repository folder) (suspend (lambda (resume) (set! held (cons resume held)))) (next repository folder))
    (git-file-tree-test:repository! "gone" "a.txt")
    (advice-add! git:path-states hold)
    (buffers:with-buffer b (options:set-local! file-tree:roots '("~/r" "~/s" "~/gone")))
    (test-runner:wait-until (lambda () (= 1 (length held))))
    (advice-remove! git:path-states hold)
    (file-tree-test:delete! "~/gone/.git")
    (check-equal? '()
      (messages (lambda ()
                  (for-each (lambda (resume) (resume void)) held)
                  (wait-lettered (append shown '("gone" "a.txt"))))))
    (buffers:with-buffer b (options:set-local! file-tree:roots '("~/r" "~/s")))
    (wait-lettered shown)))

(test "a repository deleted while it shows says nothing of git"
  (let ([said (messages (lambda ()
                          (file-tree-test:delete! "~/r/.git")
                          (wait-lettered '("r" "a.txt" "s M" "a.txt M"))
                          (file-tree-test:delete! "~/s")
                          (test-runner:wait-for-value '("r" "a.txt" "s") git-file-tree-test:lettered)
                          (file-tree-test:quiet!)))])
    (check-equal? '() (remp (lambda (m) (string=? m "Cannot read ~/s: no such folder")) said))))
