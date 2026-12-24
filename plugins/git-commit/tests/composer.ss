#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (commands) (buffers) (views) (layout) (git) (git-mode) (git-status) (git-commit) (git-status-test) (git-test repositories))

(define repo (git-status-test:fresh! "repo"))

(define (last-message) (git-status-test:git-out "repo" "log" "-1" "--format=%B"))

(define (committer-date) (git-status-test:git-out "repo" "log" "-1" "--format=%ct"))

(define ended '())

(define (commit! message arguments)
  (set! ended '())
  (let ([command (git-commit:commit-message! repo message arguments (lambda (c) (set! ended (cons (git:command-exit c) ended))))])
    (git-status-test:settle!)
    command))

(define (raised thunk) (guard (c [(and (error? c) (who-condition? c)) (list (condition-who c) (condition-message c))]) (thunk) #f))

(define (edit-b! text) (git-test/repositories:write-file! "repo/b.txt" text))

(define composed '())

(define (compose repository composition arguments) (set! composed (cons (list (git:repository-name repository) composition arguments) composed)))

(define (take-composed!) (let ([c (reverse composed)]) (set! composed '()) c))

(test "git-commit:commit-message! commits a message, less the blank lines around it, with its # lines, puts it in the history, and calls on-end with the command"
  (check (git:command? (commit! "\n \nBoth\n\n  #7 inside\n#8\n\n" '())))
  (check-equal? '("Both\n\n  #7 inside\n#8\n\n" (0) "Both\n\n  #7 inside\n#8") (list (last-message) ended (car (git-commit:messages)))))

(test "it asks as git-commit:create does with nothing staged, and as C-c C-c does of the message; a no returns #f and commits nothing"
  (git-status-test:take-asked!)
  (git-status-test:answer! #f)
  (check-equal? #f (commit! "Not this" '()))
  (git-status-test:answer! #f)
  (check-equal? #f (commit! "Not\nthis" '("--all")))
  (check-equal? '(("Nothing staged.  Commit all uncommitted changes? " "Second line is not empty.  Commit anyway? ") "Both\n\n  #7 inside\n#8\n\n")
                (list (git-status-test:take-asked!) (last-message)))
  (git-status-test:answer! #t)
  (commit! "All" '())
  (check-equal? "All\n\n" (last-message))
  (check-equal? '(git-commit:commit-message! "Nothing staged (or unstaged)") (raised (lambda () (commit! "None" '()))))
  (check-equal? '(git-commit:commit-message! "The message is empty") (raised (lambda () (commit! " \n" '("--allow-empty"))))))

(test "git-commit:check-message answers for a string what git-commit:check-style does for a buffer"
  (git-status-test:take-asked!)
  (check (git-commit:check-message "One\n\ntwo"))
  (git-status-test:answer! #f)
  (check (not (git-commit:check-message "One\ntwo")))
  (check-equal? '("Second line is not empty.  Commit anyway? ") (git-status-test:take-asked!)))

(test "with git-commit:composer, create, amend and reword call it after their questions, with the arguments for the commit and without --verbose, and open no buffer"
  (edit-b! "composed\n")
  (git-mode:refresh-repository repo)
  (buffers:with-buffer (git-status-test:status-buffer) (options:set-local! git-commit:composer compose))
  (git-status-test:answer! #f)
  (git-status-test:press! "c c")
  (check-equal? '() (take-composed!))
  (git-status-test:answer! #t)
  (git-status-test:press! "c - n c")
  (git-status-test:press! "c a")
  (git-status-test:press! "c w")
  (check-equal? '(("repo" create ("--no-verify" "--all")) ("repo" amend ("--amend")) ("repo" reword ("--amend" "--only" "--allow-empty"))) (take-composed!))
  (check-equal? "*git: repo*" (git-status-test:shown-buffer))
  (git-status-test:take-asked!))

(test "extend, a fixup and a commit that reuses a message ask for none, so they call no composer"
  (git-status-test:press! "c e")
  (views:call-with-view (git-status-test:view)
    (lambda () (commands:run git-commit:create '("--allow-empty" "--reuse-message=HEAD"))))
  (git-status-test:settle!)
  (check-equal? '(() 2) (list (take-composed!) (length (git:commits repo "HEAD~2..HEAD" 9))))
  (git-test/repositories:git! "repo" "reset" "-q" "HEAD~1"))

(test "a published commit is asked about when the amend is composed, and not again when it is made; one no composer asked about is asked about then"
  (options:set! git-commit:published-branches '("main"))
  (git-status-test:take-asked!)
  (git-status-test:answer! #t)
  (git-status-test:press! "c a")
  (commit! "Amended" '("--amend"))
  (check-equal? '(1 "Amended\n\n") (list (length (git-status-test:take-asked!)) (last-message)))
  (git-status-test:answer! #f)
  (check-equal? '(git-mode:confirm "Abort") (raised (lambda () (commit! "Again" '("--amend")))))
  (check-equal? '(1 "Amended\n\n") (list (length (git-status-test:take-asked!)) (last-message)))
  (options:unset! git-commit:published-branches))

(test "a reword that keeps the committer date keeps it when its message comes from a composer"
  (git-test/repositories:run! "repo" "sh" "-c" "GIT_COMMITTER_DATE='@1700000000 +0000' git commit -q --amend --no-edit")
  (git-mode:refresh-repository repo)
  (options:set! git-commit:reword-override-date? #f)
  (git-status-test:press! "c w")
  (commit! "Reworded" (caddr (car (take-composed!))))
  (check-equal? '("Reworded\n\n" "1700000000\n") (list (last-message) (committer-date)))
  (options:unset! git-commit:reword-override-date?))

(test "git-commit:display-diff shows what a commit with the arguments will hold"
  (edit-b! "shown\n")
  (git-commit:display-diff repo '("--all"))
  (check (exists (lambda (b) (git-status-test:contains? (buffers:name b) "git-diff")) (buffers:all))))

(test "a merge with only unstaged changes is asked about once, as the message is begun"
  (git-test/repositories:git! "repo" "commit" "-qam" "All in")
  (git-test/repositories:run! "repo" "sh" "-c" "git merge -q --no-commit -s ours $(git commit-tree HEAD~1^{tree} -p HEAD~1 -m Side)")
  (edit-b! "unstaged\n")
  (git-mode:refresh-repository repo)
  (git-status-test:take-asked!)
  (git-status-test:answer! #t)
  (git-status-test:press! "c c")
  (commit! "Merged" '())
  (check-equal? '(1 "Merged\n\n") (list (length (git-status-test:take-asked!)) (last-message))))

(test "create with --signoff or --author= and nothing staged asks what to commit, since git would commit nothing"
  (for-each
    (lambda (argument)
      (git-status-test:take-asked!)
      (git-status-test:answer! #f)
      (views:call-with-view (git-status-test:view) (lambda () (commands:run git-commit:create (list argument))))
      (check-equal? '("Nothing staged.  Commit all uncommitted changes? ") (git-status-test:take-asked!)))
    '("--signoff" "--author=Ada <ada@example.org>")))
