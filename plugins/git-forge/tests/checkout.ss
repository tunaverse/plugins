#!tuna
(import (tuna) (test) (test-runner) (git) (git-branches) (hooks) (processes)
        (ask) (options) (git-status) (git-remotes) (git-status-test) (git-forge) (git-forge model)
        (git-forge failure) (git-forge-test repositories))

;; git-mode says each command Git refuses, as the cases below ask of it.
(options:set! ask:message-writer (lambda (text) (void)))
(options:set! git-forge:fetch-automatically? #f)

(define (path name) (string-append (getenv "HOME") "/" name))

(define git git-forge-test/repositories:run!)

(define (bare name) (git-forge-test/repositories:bare name))

(define seed (git-forge-test/repositories:forge! "octo/widget" "forker/widget"))

(define start (git seed "rev-parse" "main"))

(define (propose! number branch where file text)
  (git seed "switch" "-q" "-C" (format "work-~a" number) start)
  (let ([head (git-forge-test/repositories:commit! seed file text)])
    (when where
      (git seed "push" "-q" "-f" (bare where) (string-append "HEAD:refs/heads/" branch)))
    (git seed "push" "-q" "-f" (bare "octo/widget") (format "HEAD:refs/pull/~a/head" number))
    head))

(define (push-more! number branch where file text)
  (git seed "switch" "-q" (format "work-~a" number))
  (let ([head (git-forge-test/repositories:commit! seed file text)])
    (git seed "push" "-q" (bare where) (string-append "HEAD:refs/heads/" branch))
    (git seed "push" "-q" (bare "octo/widget") (format "HEAD:refs/pull/~a/head" number))
    head))

(define (pull-request number branch head from edits? . state)
  (let ([repository (git-forge/model:make-repository (git-forge/model:make-host 'github "github.example") "octo" "widget")])
    (git-forge/model:make-topic repository number "A change" (if (pair? state) (car state) 'open) #f "grace" "" 0 0 "" '() '() 0
      (git-forge/model:make-pull "main" start branch head from edits? "main" #f #f 1 0 1 #f #f '() '() #f #f #f)
      #f)))

(define clones 0)

(define (clone!)
  (set! clones (+ clones 1))
  (let ([folder (git-forge-test/repositories:clone! "octo/widget" (path (format "clone~a" clones)))])
    (git:find-repository folder)))

(define (in r . arguments) (apply git (git:repository-root r) arguments))

(define (config r key) (git:config r key))

(define (branch r) (git:head-branch r))

(define (tip r name) (git:resolve-commit r (string-append "refs/heads/" name)))

(define (branch-names r) (in r "for-each-ref" "--format=%(refname:short)" "refs/heads"))

(define (contains? text part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length text))
         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(define (fails-with? part thunk)
  (guard (c [(git-forge/failure:failure? c) (contains? (condition-message c) part)])
    (thunk)
    #f))

(define (git-refuses? thunk)
  (guard (c [(git:failed-condition? c) #t])
    (thunk)
    #f))

(define same-head (propose! 1 "fix-button" "octo/widget" "button" "one\n"))

(test "a pull request of the same repository gets its own branch, which pulls and pushes there"
  (let ([r (clone!)])
    (let-values ([(name folder) (git-forge:checkout r (pull-request 1 "fix-button" same-head "octo/widget" #f))])
      (check-equal? "fix-button" name)
      (check-equal? "fix-button" (branch r))
      (check-equal? same-head (tip r "fix-button")))
    (check-equal? "origin" (config r "branch.fix-button.remote"))
    (check-equal? "refs/heads/fix-button" (config r "branch.fix-button.merge"))
    (check (not (config r "branch.fix-button.pushRemote")))
    (in r "commit" "-q" "--allow-empty" "-m" "Mine")
    (in r "push" "-q")
    (check-equal? (tip r "fix-button") (git (bare "octo/widget") "rev-parse" "fix-button"))
    (git seed "push" "-q" "-f" (bare "octo/widget") (string-append same-head ":refs/heads/fix-button"))))

(test "asked again, the same branch moves forward to the pull request's new commits"
  (let* ([head (propose! 2 "grow" "octo/widget" "grow" "one\n")]
         [r (clone!)])
    (git-forge:checkout r (pull-request 2 "grow" head "octo/widget" #f))
    (in r "switch" "-q" "main")
    (let ([more (push-more! 2 "grow" "octo/widget" "grow" "two\n")])
      (let-values ([(name folder) (git-forge:checkout r (pull-request 2 "grow" more "octo/widget" #f))])
        (check-equal? "grow" name))
      (check-equal? "grow" (branch r))
      (check-equal? more (tip r "grow"))
      (let ([most (push-more! 2 "grow" "octo/widget" "grow" "three\n")])
        (git-forge:checkout r (pull-request 2 "grow" most "octo/widget" #f))
        (check-equal? most (tip r "grow"))
        (check-equal? "grow\nmain" (branch-names r))))))

(define fork-head (propose! 3 "feature" "forker/widget" "feature" "one\n"))

(test "a fork that allows edits is pushed to by its address, with no remote added"
  (let ([r (clone!)])
    (git-forge:checkout r (pull-request 3 "feature" fork-head "forker/widget" #t))
    (check-equal? "feature" (branch r))
    (check-equal? "git@github.example:forker/widget.git" (config r "branch.feature.remote"))
    (check-equal? "git@github.example:forker/widget.git" (config r "branch.feature.pushRemote"))
    (check-equal? "refs/heads/feature" (config r "branch.feature.merge"))
    (check-equal? '("origin") (git:remotes r))
    (in r "pull" "-q")
    (in r "commit" "-q" "--allow-empty" "-m" "A maintainer's fix")
    (in r "push" "-q")
    (check-equal? (tip r "feature") (git (bare "forker/widget") "rev-parse" "feature"))
    (in r "switch" "-q" "main")
    (git-forge:checkout r (pull-request 3 "feature" fork-head "forker/widget" #t))
    (check-equal? "feature" (branch r))
    (check-equal? "feature\nmain" (branch-names r))
    (git seed "push" "-q" "-f" (bare "forker/widget") (string-append fork-head ":refs/heads/feature"))))

(test "a branch from a fork, under its own name, is pulled and pushed by git-remotes' push remote"
  (let* ([head (propose! 5 "typo" "forker/widget" "typo" "one\n")]
         [r (clone!)])
    (git-forge:checkout r (pull-request 5 "typo" head "forker/widget" #t))
    (git-status:show r)
    (git-status-test:settle!)
    (let ([more (push-more! 5 "typo" "forker/widget" "typo" "two\n")])
      (git-status-test:press! "F p")
      (git-status-test:settle!)
      (check-equal? more (tip r "typo")))
    (in r "commit" "-q" "--allow-empty" "-m" "A maintainer's fix")
    (git-status-test:press! "P p")
    (git-status-test:settle!)
    (check-equal? (tip r "typo") (git (bare "forker/widget") "rev-parse" "typo"))))

(test "a fork that does not allow edits is pulled from the pull request and not pushed to"
  (let ([r (clone!)])
    (git-forge:checkout r (pull-request 3 "feature" fork-head "forker/widget" #f))
    (check-equal? "git@github.example:octo/widget.git" (config r "branch.feature.remote"))
    (check-equal? "git@github.example:octo/widget.git" (config r "branch.feature.pushRemote"))
    (check-equal? "refs/pull/3/head" (config r "branch.feature.merge"))
    (in r "pull" "-q")
    (in r "commit" "-q" "--allow-empty" "-m" "Mine")
    (check (git-refuses? (lambda () (git:run r '("push")))))
    (check-equal? fork-head (git (bare "forker/widget") "rev-parse" "feature"))
    (check-equal? "main" (git (bare "octo/widget") "for-each-ref" "--format=%(refname:short)" "refs/heads/main" "refs/heads/feature"))))

;; The local forge takes a push to refs/pull, which GitHub refuses, so what
;; is asked of it here is that no branch appears.
(test "P p on a fork that does not allow edits goes to the pull request's ref, making no branch"
  (let* ([head (propose! 17 "locked" "forker/widget" "locked" "one\n")]
         [r (clone!)])
    (git-forge:checkout r (pull-request 17 "locked" head "forker/widget" #f))
    (in r "commit" "-q" "--allow-empty" "-m" "Mine")
    (git-status:show r)
    (git-status-test:settle!)
    (let ([branches (lambda () (map (lambda (name) (git (bare name) "for-each-ref" "--format=%(refname)" "refs/heads"))
                                 '("octo/widget" "forker/widget")))])
      (let ([before (branches)])
        (git-status-test:press! "P p")
        (git-status-test:settle!)
        (check-equal? before (branches))
        (check-equal? (tip r "locked") (git (bare "octo/widget") "rev-parse" "refs/pull/17/head"))))))

(test "pr-N of a fork that allows edits is pushed to the fork's branch and pulled from it"
  (let ([head (propose! 18 "shared" "forker/widget" "shared" "one\n")]
        [r (clone!)])
    (in r "switch" "-q" "-c" "shared")
    (in r "commit" "-q" "--allow-empty" "-m" "Unrelated")
    (in r "switch" "-q" "main")
    (git-forge:checkout r (pull-request 18 "shared" head "forker/widget" #t))
    (check-equal? "pr-18" (branch r))
    (git-status:show r)
    (git-status-test:settle!)
    (let ([more (push-more! 18 "shared" "forker/widget" "shared" "two\n")])
      (git-status-test:press! "F p")
      (git-status-test:settle!)
      (check-equal? more (tip r "pr-18")))
    (in r "commit" "-q" "--allow-empty" "-m" "A maintainer's fix")
    (git-status-test:press! "P p")
    (git-status-test:settle!)
    (check-equal? (tip r "pr-18") (git (bare "forker/widget") "rev-parse" "shared"))
    (check-equal? "" (git (bare "forker/widget") "for-each-ref" "refs/heads/pr-18"))))

(test "pr-N of a fork that is already a remote is pushed to the fork's branch"
  (let ([head (propose! 19 "main" #f "theirs" "one\n")]
        [r (clone!)])
    (git seed "push" "-q" "-f" (bare "forker/widget") (string-append head ":refs/heads/main"))
    (in r "remote" "add" "forker" "git@github.example:forker/widget.git")
    (git-forge:checkout r (pull-request 19 "main" head "forker/widget" #t))
    (check-equal? "git@github.example:forker/widget.git" (config r "branch.pr-19.pushRemote"))
    (in r "commit" "-q" "--allow-empty" "-m" "A maintainer's fix")
    (check (git-refuses? (lambda () (git:run r '("push")))))
    (git-status:show r)
    (git-status-test:settle!)
    (git-status-test:press! "P p")
    (git-status-test:settle!)
    (check-equal? (tip r "pr-19") (git (bare "forker/widget") "rev-parse" "main"))
    (check-equal? "" (git (bare "forker/widget") "for-each-ref" "refs/heads/pr-19"))
    (git seed "push" "-q" "-f" (bare "forker/widget") (string-append start ":refs/heads/main"))))

(test "a fork that is gone is checked out from the pull request"
  (let ([head (propose! 4 "orphan" #f "orphan" "one\n")]
        [r (clone!)])
    (git-forge:checkout r (pull-request 4 "orphan" head #f #f))
    (check-equal? "orphan" (branch r))
    (check-equal? head (tip r "orphan"))
    (check-equal? "refs/pull/4/head" (config r "branch.orphan.merge"))))

(test "a fork that is already a remote is tracked through that remote"
  (let ([r (clone!)])
    (in r "remote" "add" "forker" "git@github.example:forker/widget.git")
    (git-forge:checkout r (pull-request 3 "feature" fork-head "forker/widget" #t))
    (check-equal? "forker" (config r "branch.feature.remote"))
    (check-equal? "refs/heads/feature" (config r "branch.feature.merge"))
    (check-equal? fork-head (git:resolve-commit r "refs/remotes/forker/feature"))))

(test "a branch name already taken by something else gives way to pr-N, and that branch is left alone"
  (let ([r (clone!)])
    (in r "switch" "-q" "-c" "feature")
    (in r "commit" "-q" "--allow-empty" "-m" "Mine")
    (let ([mine (tip r "feature")])
      (let-values ([(name folder) (git-forge:checkout r (pull-request 3 "feature" fork-head "forker/widget" #t))])
        (check-equal? "pr-3" name))
      (check-equal? mine (tip r "feature"))
      (check-equal? fork-head (tip r "pr-3"))
      (in r "switch" "-q" "main")
      (let-values ([(name folder) (git-forge:checkout r (pull-request 3 "feature" fork-head "forker/widget" #t))])
        (check-equal? "pr-3" name)))))

(test "a pull request from a fork's main branch is pr-N"
  (let ([head (propose! 5 "main" #f "theirs" "one\n")]
        [r (clone!)])
    (let ([before (tip r "main")])
      (let-values ([(name folder) (git-forge:checkout r (pull-request 5 "main" head "forker/widget" #f))])
        (check-equal? "pr-5" name))
      (check-equal? before (tip r "main")))))

(test "a branch with commits of its own that the pull request has parted from is left as it is, and nothing is switched"
  (let ([head (propose! 6 "parted" "octo/widget" "parted" "one\n")]
        [r (clone!)])
    (git-forge:checkout r (pull-request 6 "parted" head "octo/widget" #f))
    (in r "commit" "-q" "--allow-empty" "-m" "Mine")
    (in r "switch" "-q" "main")
    (let ([mine (tip r "parted")]
          [more (push-more! 6 "parted" "octo/widget" "parted" "two\n")])
      (check (fails-with? "it is left as it is"
               (lambda () (git-forge:checkout r (pull-request 6 "parted" more "octo/widget" #f)))))
      (check-equal? "main" (branch r))
      (check-equal? mine (tip r "parted"))
      (in r "switch" "-q" "parted")
      (check (fails-with? "it is left as it is"
               (lambda () (git-forge:checkout r (pull-request 6 "parted" more "octo/widget" #f)))))
      (check-equal? mine (tip r "parted")))))

(test "a branch with commits of its own on top of the pull request's is switched to and not moved"
  (let ([head (propose! 7 "ahead" "octo/widget" "ahead" "one\n")]
        [r (clone!)])
    (git-forge:checkout r (pull-request 7 "ahead" head "octo/widget" #f))
    (in r "commit" "-q" "--allow-empty" "-m" "Mine")
    (in r "switch" "-q" "main")
    (let ([mine (tip r "ahead")])
      (git-forge:checkout r (pull-request 7 "ahead" head "octo/widget" #f))
      (check-equal? "ahead" (branch r))
      (check-equal? mine (tip r "ahead")))))

(define (read-file r name)
  (call-with-input-file (string-append (git:repository-root r) name) get-string-all))

(define (write-file! r name text) (git-forge-test/repositories:write! (git:repository-root r) name text))

(test "uncommitted changes in the way of a new branch make Git refuse, and nothing changes"
  (let ([head (propose! 8 "dirty" "octo/widget" "readme" "theirs\n")]
        [r (clone!)])
    (write-file! r "readme" "not committed\n")
    (check (git-refuses? (lambda () (git-forge:checkout r (pull-request 8 "dirty" head "octo/widget" #f)))))
    (check-equal? "main" (branch r))
    (check-equal? "main" (branch-names r))
    (check-equal? "not committed\n" (read-file r "readme"))
    (check (not (config r "branch.dirty.remote")))))

(test "uncommitted changes in the way of moving a branch forward leave the branch and the checkout as they were"
  (let ([head (propose! 9 "later" "octo/widget" "later" "one\n")]
        [r (clone!)])
    (git-forge:checkout r (pull-request 9 "later" head "octo/widget" #f))
    (in r "switch" "-q" "main")
    (in r "config" "merge.autoStash" "true")
    (let ([more (push-more! 9 "later" "octo/widget" "readme" "theirs\n")])
      (write-file! r "readme" "not committed\n")
      (check (git-refuses? (lambda () (git-forge:checkout r (pull-request 9 "later" more "octo/widget" #f)))))
      (check-equal? "main" (branch r))
      (check-equal? head (tip r "later"))
      (check-equal? "not committed\n" (read-file r "readme"))
      (check-equal? "" (in r "stash" "list"))
      (in r "switch" "-q" "later")
      (check (git-refuses? (lambda () (git-forge:checkout r (pull-request 9 "later" more "octo/widget" #f)))))
      (check-equal? head (tip r "later"))
      (check-equal? "not committed\n" (read-file r "readme")))))

(test "an ignored file is not written over, by a new branch or by one moving forward"
  (let ([head (propose! 10 "secrets" "octo/widget" ".env" "theirs\n")]
        [r (clone!)])
    (write-file! r ".git/info/exclude" ".env\nlocal\n")
    (write-file! r ".env" "mine\n")
    (check (git-refuses? (lambda () (git-forge:checkout r (pull-request 10 "secrets" head "octo/widget" #f)))))
    (check-equal? "mine\n" (read-file r ".env"))
    (check-equal? "main" (branch r))
    (delete-file (string-append (git:repository-root r) ".env"))
    (git-forge:checkout r (pull-request 10 "secrets" head "octo/widget" #f))
    (let ([more (push-more! 10 "secrets" "octo/widget" "local" "theirs\n")])
      (write-file! r "local" "mine\n")
      (check (git-refuses? (lambda () (git-forge:checkout r (pull-request 10 "secrets" more "octo/widget" #f)))))
      (check-equal? "mine\n" (read-file r "local"))
      (check-equal? head (tip r "secrets")))))

(test "a closed pull request whose branch is gone is checked out from the pull request"
  (let ([head (propose! 11 "gone" #f "gone" "one\n")]
        [r (clone!)])
    (git-forge:checkout r (pull-request 11 "gone" head "octo/widget" #f 'closed))
    (check-equal? head (tip r "gone"))
    (check-equal? "refs/pull/11/head" (config r "branch.gone.merge"))))

(test "a new worktree, asked for twice, is one worktree whose branch moves forward"
  (let ([head (propose! 12 "beside" "octo/widget" "beside" "one\n")]
        [r (clone!)])
    (let ([folder (path "beside")])
      (let-values ([(name where) (git-forge:checkout-in-worktree r (pull-request 12 "beside" head "octo/widget" #f) folder)])
        (check-equal? "beside" name)
        (check-equal? folder where))
      (check-equal? "main" (branch r))
      (check-equal? head (git folder "rev-parse" "HEAD"))
      (check-equal? "origin" (config r "branch.beside.remote"))
      (let ([more (push-more! 12 "beside" "octo/widget" "beside" "two\n")])
        (let-values ([(name where) (git-forge:checkout-in-worktree r (pull-request 12 "beside" more "octo/widget" #f) (path "other"))])
          (check-equal? "beside" name)
          (check-equal? folder where))
        (check (not (file-exists? (path "other"))))
        (check-equal? more (git folder "rev-parse" "HEAD"))
        (check (fails-with? "is checked out in"
                 (lambda () (git-forge:checkout r (pull-request 12 "beside" more "octo/widget" #f)))))
        (check-equal? "main" (branch r))))))

(test "a branch there already gets a worktree and then moves forward in it"
  (let ([head (propose! 13 "idle" "octo/widget" "idle" "one\n")]
        [r (clone!)])
    (git-forge:checkout r (pull-request 13 "idle" head "octo/widget" #f))
    (in r "switch" "-q" "main")
    (let ([more (push-more! 13 "idle" "octo/widget" "idle" "two\n")]
          [folder (path "idle")])
      (git-forge:checkout-in-worktree r (pull-request 13 "idle" more "octo/widget" #f) folder)
      (check-equal? more (git folder "rev-parse" "HEAD"))
      (check-equal? "idle" (git folder "symbolic-ref" "--short" "HEAD")))))

(test "a worktree refused because the folder holds something makes no branch"
  (let ([head (propose! 14 "full" "octo/widget" "full" "one\n")]
        [r (clone!)])
    (mkdir (path "full"))
    (git-forge-test/repositories:write! (path "full") "mine" "mine\n")
    (check (git-refuses? (lambda () (git-forge:checkout-in-worktree r (pull-request 14 "full" head "octo/widget" #f) (path "full")))))
    (check-equal? "main" (branch-names r))))

(test "the range of an open pull request is what it changes since it left its base branch, kept under refs/forge"
  (let ([head (propose! 15 "diffed" "forker/widget" "diffed" "one\n")]
        [r (clone!)])
    (git seed "switch" "-q" "-C" "on-main" start)
    (git-forge-test/repositories:commit! seed "since" "main went on\n")
    (git seed "push" "-q" (bare "octo/widget") "HEAD:main")
    (let ([range (git-forge:diff-range r (pull-request 15 "diffed" head "forker/widget" #f))])
      (check-equal? (string-append start ".." head) range)
      (check-equal? "diffed" (in r "diff" "--name-only" range)))
    (check-equal? head (git:resolve-commit r (string-append "refs/forge/github.example/15/" head)))
    (check (not (for-all (lambda (shown?) (shown? (string-append "refs/forge/github.example/15/" head)))
                  (hooks:entries git-branches:refs-shown?))))
    (check (for-all (lambda (shown?) (shown? "refs/heads/main")) (hooks:entries git-branches:refs-shown?)))
    (git seed "push" "-q" "-f" (bare "octo/widget") (string-append start ":refs/heads/main"))))

(test "the range of a merged pull request starts at the base commit the forge recorded, though the branch holds the head by now"
  (let ([head (propose! 16 "merged" #f "merged" "one\n")])
    (git seed "push" "-q" (bare "octo/widget") (string-append head ":refs/heads/main"))
    (let* ([r (clone!)]
           [range (git-forge:diff-range r (pull-request 16 "merged" head #f #f 'merged))])
      (check-equal? (string-append start ".." head) range))
    (git seed "push" "-q" "-f" (bare "octo/widget") (string-append start ":refs/heads/main"))))

(test "an issue has nothing to check out, and a clone without the repository says which it needs"
  (let ([r (clone!)]
        [elsewhere (git-forge/model:make-topic
                     (git-forge/model:make-repository (git-forge/model:make-host 'github "github.example") "other" "thing")
                     1 "A change" 'open #f "grace" "" 0 0 "" '() '() 0
                     (git-forge/model:make-pull "main" start "x" start "other/thing" #f "main" #f #f 1 0 1 #f #f '() '() #f #f #f)
                     #f)])
    (check (fails-with? "No remote of this repository is other/thing" (lambda () (git-forge:checkout r elsewhere))))))
