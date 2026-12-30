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
      #f #f #f #f #f)))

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

(define (read-file r name)
  (call-with-input-file (string-append (git:repository-root r) name) get-string-all))

(define (write-file! r name text) (git-forge-test/repositories:write! (git:repository-root r) name text))

(define (branches-of name) (git (bare name) "for-each-ref" "--format=%(objectname) %(refname)" "refs/heads"))

(define (both-bares) (list (branches-of "octo/widget") (branches-of "forker/widget")))

;; A push refused because its remote is no remote and no address, which Git
;; names in saying so.
(define (no-push? r)
  (guard (c [(error? c)
             (contains? (call-with-string-output-port (lambda (port) (display-condition c port)))
               "'pull-request-cannot-be-pushed' does not appear to be a git repository")])
    (in r "push")
    #f))

;; A maintainer, who has write access, with each push.default.
(define (refuses-every-push? r)
  (for-all (lambda (value)
             (in r "config" "push.default" value)
             (let ([refused (git-refuses? (lambda () (git:run r '("push"))))])
               (in r "config" "--unset" "push.default")
               refused))
    '("simple" "current" "upstream" "matching" "nothing")))

(test "a pull request that cannot be pushed back is pr-N, pushes nowhere under any push.default and F p pulls it"
  (git seed "push" "-q" "-f" (bare "octo/widget") (string-append start ":refs/heads/develop"))
  (let* ([head (propose! 20 "develop" "forker/widget" "develop" "one\n")]
         [r (clone!)])
    (let-values ([(name folder) (git-forge:checkout r (pull-request 20 "develop" head "forker/widget" #f))])
      (check-equal? "pr-20" name))
    (check-equal? "origin" (config r "branch.pr-20.remote"))
    (check-equal? "refs/pull/20/head" (config r "branch.pr-20.merge"))
    (check-equal? "pull-request-cannot-be-pushed" (config r "branch.pr-20.pushRemote"))
    (in r "commit" "-q" "--allow-empty" "-m" "Mine")
    (let ([before (both-bares)])
      (check (no-push? r))
      (check (refuses-every-push? r))
      (git-status:show r)
      (git-status-test:settle!)
      (git-status-test:press! "P p")
      (git-status-test:settle!)
      (check (not (eqv? 0 (git:command-exit (car (reverse (git:commands r)))))))
      (check-equal? before (both-bares)))
    (in r "reset" "-q" "--hard" head)
    (let ([more (push-more! 20 "develop" "forker/widget" "develop" "two\n")])
      (git-status-test:press! "F p")
      (git-status-test:settle!)
      (check-equal? more (tip r "pr-20")))))

(test "a closed pull request, and one whose head is the repository's main branch, are pr-N and write no branch"
  (let* ([closed (propose! 21 "shut" "octo/widget" "shut" "one\n")]
         [release (propose! 22 "main" #f "release" "one\n")]
         [r (clone!)]
         [before (both-bares)])
    (let-values ([(name folder) (git-forge:checkout r (pull-request 21 "shut" closed "octo/widget" #f 'closed))])
      (check-equal? "pr-21" name))
    (in r "switch" "-q" "main")
    (let-values ([(name folder) (git-forge:checkout r (pull-request 22 "main" release "octo/widget" #f))])
      (check-equal? "pr-22" name))
    (in r "commit" "-q" "--allow-empty" "-m" "Mine")
    (check (no-push? r))
    (check (refuses-every-push? r))
    (check (guard (c [(error? c) #t]) (in r "rev-parse" "pr-22@{upstream}") #f))
    (git-status:show r)
    (git-status-test:settle!)
    (git-status-test:press! "P p")
    (git-status-test:settle!)
    (check-equal? before (both-bares))))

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
    (check-equal? "pr-4" (branch r))
    (check-equal? head (tip r "pr-4"))
    (check-equal? "refs/pull/4/head" (config r "branch.pr-4.merge"))
    (check (no-push? r))))

(test "a fork that is already a remote is tracked through that remote"
  (let ([r (clone!)])
    (in r "remote" "add" "forker" "git@github.example:forker/widget.git")
    (git-forge:checkout r (pull-request 3 "feature" fork-head "forker/widget" #t))
    (check-equal? "forker" (config r "branch.feature.remote"))
    (check-equal? "forker" (config r "branch.feature.pushRemote"))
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

(test "a head whose name Git already reads as something else, or cannot hold beside a branch, is pr-N"
  (let ([head (propose! 23 "origin/main" "octo/widget" "named" "one\n")])
    (for-each (lambda (name) (git seed "push" "-q" "-f" (bare "octo/widget") (string-append head ":refs/heads/" name)))
      '("heads/main" "refs/heads/x" "remotes/y" "upstream/new" "v1" "wide" "deep/x"))
    (for-each
      (lambda (name)
        (let ([r (clone!)])
          (in r "remote" "add" "upstream" "git@github.example:other/thing.git")
          (in r "tag" "v1")
          (in r "branch" "wide/x")
          (in r "branch" "deep")
          (let-values ([(branch folder) (git-forge:checkout r (pull-request 23 name head "octo/widget" #f))])
            (check-equal? "pr-23" branch))
          (check-equal? "" (in r "status" "--porcelain"))
          (check-equal? start (git:resolve-commit r "origin/main"))))
      '("origin/main" "heads/main" "refs/heads/x" "remotes/y" "upstream/new" "v1" "wide" "deep/x"))
    (for-each (lambda (name) (git seed "push" "-q" (bare "octo/widget") (string-append ":refs/heads/" name)))
      '("origin/main" "heads/main" "refs/heads/x" "remotes/y" "upstream/new" "v1" "wide" "deep/x"))))

(test "a checkout that cannot make either branch name leaves the files and the index as they were"
  (let ([head (propose! 24 "stuck" "octo/widget" "stuck" "one\n")]
        [r (clone!)])
    (in r "branch" "stuck/x")
    (in r "branch" "pr-24/x")
    (check (fails-with? "stuck" (lambda () (git-forge:checkout r (pull-request 24 "stuck" head "octo/widget" #f)))))
    (check-equal? "main" (branch r))
    (check-equal? "" (in r "status" "--porcelain"))
    (check-equal? "main\npr-24/x\nstuck/x" (branch-names r))))

(define (file-text path) (call-with-input-file path get-string-all))

(define (allowing-files . arguments) (cons* "-c" "protocol.file.allow=always" arguments))

(test "submodule.recurse does not let a checkout write over uncommitted work in a submodule"
  (let ([library (path "library")])
    (git (path "") "init" "-q" library)
    (git-forge-test/repositories:commit! library "a" "committed\n")
    (git seed "switch" "-q" "-C" "work-25" start)
    (apply git seed (allowing-files "submodule" "add" "-q" library "sub"))
    (git seed "commit" "-qm" "Add sub")
    (let ([first (git seed "rev-parse" "HEAD")])
      (git seed "push" "-q" "-f" (bare "octo/widget") (string-append first ":refs/heads/with-sub") (string-append first ":refs/pull/25/head"))
      (git-forge-test/repositories:commit! library "b" "new\n")
      (git (string-append seed "/sub") "pull" "-q")
      (git seed "commit" "-qam" "Move sub")
      (let ([second (git seed "rev-parse" "HEAD")]
            [r (clone!)])
        (git seed "push" "-q" "-f" (bare "octo/widget") (string-append second ":refs/heads/moved") (string-append second ":refs/pull/26/head"))
        (git-forge:checkout r (pull-request 25 "with-sub" first "octo/widget" #f))
        (apply in r (allowing-files "submodule" "update" "--init" "-q"))
        (in r "-C" "sub" "fetch" "-q")
        (in r "config" "submodule.recurse" "true")
        (git-forge-test/repositories:write! (string-append (git:repository-root r) "sub") "a" "mine\n")
        (git-forge:checkout r (pull-request 26 "moved" second "octo/widget" #f))
        (check-equal? "moved" (branch r))
        (check-equal? "mine\n" (read-file r "sub/a"))
        (in r "switch" "-q" "--no-recurse-submodules" "with-sub")
        (git-forge:checkout r (pull-request 26 "moved" second "octo/widget" #f))
        (check-equal? "mine\n" (read-file r "sub/a"))))
    (git seed "switch" "-q" "-C" "work-25" start)))

(define (rewrite! number name file text)
  (git seed "switch" "-q" "-C" (format "work-~a" number) start)
  (let ([head (git-forge-test/repositories:commit! seed file text)])
    (git seed "push" "-q" "-f" (bare "octo/widget") (string-append "HEAD:refs/heads/" name) (format "HEAD:refs/pull/~a/head" number))
    head))

(define (kept r number commit) (git:resolve-commit r (format "refs/forge/github.example/~a/~a" number commit)))

(define (again r number name head)
  (git-forge:checkout r (pull-request number name head "octo/widget" #f)))

(test "a rewritten pull request moves its branch, when the branch holds nothing of yours, keeping what it held"
  (let ([first (propose! 27 "redone" "octo/widget" "redone" "one\n")]
        [r (clone!)])
    (again r 27 "redone" first)
    (let ([second (rewrite! 27 "redone" "redone" "two\n")])
      (again r 27 "redone" second)
      (check-equal? "redone" (branch r))
      (check-equal? second (tip r "redone"))
      (check-equal? "two\n" (read-file r "redone"))
      (check-equal? first (kept r 27 first))
      (check-equal? "" (in r "status" "--porcelain"))
      (in r "switch" "-q" "main")
      (let ([third (rewrite! 27 "redone" "redone" "three\n")])
        (again r 27 "redone" third)
        (check-equal? (list "redone" third) (list (branch r) (tip r "redone")))))))

(test "a rewritten pull request moves no branch over uncommitted work, an ignored file or a commit of yours"
  (let ([first (propose! 28 "careful" "octo/widget" "careful" "one\n")]
        [r (clone!)])
    (again r 28 "careful" first)
    (let ([second (rewrite! 28 "careful" "careful" "two\n")])
      (write-file! r "careful" "not committed\n")
      (check (git-refuses? (lambda () (again r 28 "careful" second))))
      (check-equal? (list "careful" first "not committed\n") (list (branch r) (tip r "careful") (read-file r "careful")))
      (in r "checkout" "-q" "--" "careful")
      (write-file! r ".git/info/exclude" "secret\n")
      (write-file! r "secret" "mine\n")
      (let ([third (rewrite! 28 "careful" "secret" "theirs\n")])
        (check (git-refuses? (lambda () (again r 28 "careful" third))))
        (check-equal? (list first "mine\n") (list (tip r "careful") (read-file r "secret")))
        (in r "switch" "-q" "main")
        (check (git-refuses? (lambda () (again r 28 "careful" third))))
        (check-equal? (list "main" first "mine\n") (list (branch r) (tip r "careful") (read-file r "secret")))
        (delete-file (string-append (git:repository-root r) "secret"))
        (in r "switch" "-q" "careful")
        (in r "commit" "-q" "--allow-empty" "-m" "Mine")
        (let ([mine (tip r "careful")])
          (check (fails-with? "it is left as it is" (lambda () (again r 28 "careful" third))))
          (check-equal? mine (tip r "careful")))))))

(test "a rewritten pull request moves its branch in the worktree that has it"
  (let ([first (propose! 29 "aside" "octo/widget" "aside" "one\n")]
        [r (clone!)])
    (let ([folder (path "aside")])
      (git-forge:checkout-in-worktree r (pull-request 29 "aside" first "octo/widget" #f) folder)
      (let ([second (rewrite! 29 "aside" "aside" "two\n")])
        (git-forge:checkout-in-worktree r (pull-request 29 "aside" second "octo/widget" #f) folder)
        (check-equal? second (git folder "rev-parse" "HEAD"))
        (check-equal? "" (git folder "status" "--porcelain"))))))

(test "a worktree whose folder is gone is not given back as if there"
  (let ([head (propose! 30 "lost" "octo/widget" "lost" "one\n")]
        [r (clone!)])
    (let ([folder (path "lost")])
      (git-forge:checkout-in-worktree r (pull-request 30 "lost" head "octo/widget" #f) folder)
      (rename-file folder (path "moved-away"))
      (check (fails-with? "which is not there"
               (lambda () (git-forge:checkout-in-worktree r (pull-request 30 "lost" head "octo/widget" #f) folder)))))))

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
    (check-equal? head (tip r "pr-11"))
    (check-equal? "refs/pull/11/head" (config r "branch.pr-11.merge"))))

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
                     #f #f #f #f #f)])
    (check (fails-with? "No remote of this repository is other/thing" (lambda () (git-forge:checkout r elsewhere))))))
