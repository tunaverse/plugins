#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (buffers) (document) (views) (layout) (layout-split) (editing) (files)
        (ui) (git) (git-mode) (git-status) (git-apply) (with-editor) (git-commit) (git-remotes) (transient-test) (git-status-test)
        (git-test repositories))

(define repo (git-status-test:fresh! "repo"))

(define git! git-test/repositories:git!)

(define (last-command) (git:command-arguments (car (reverse (git:commands repo)))))

(define (out . arguments) (apply git-status-test:git-out "repo" arguments))

(define (unmerged?)
  (exists (lambda (l) (and (> (string-length l) 8) (string=? "Unmerged" (substring l 0 8)))) (git-status-test:status)))

(define push-arguments
  '("Arguments" ("- f" "Force with lease" "--force-with-lease") ("- F" "Force" "--force") ("- h" "Disable hooks" "--no-verify")
    ("- n" "Dry run" "--dry-run") ("- T" "Include all tags" "--tags") ("- t" "Include related annotated tags" "--follow-tags")))

;; A menu shows at once and reads its branch in a task of its own, with
;; git queries that no event marks, so this waits for what it shows.
(define (menu-shows! keys expected)
  (git-status-test:press! keys)
  (test-runner:wait-until (lambda () (equal? expected (transient-test:menu)))))

(define push-groups
  '(("Push" ("o" "another branch") ("r" "explicit refspecs") ("m" "matching branches") ("T" "a tag") ("t" "all tags"))
    ("Configure" ("C" "Set variables..."))))

(define (pull-groups branch)
  (list (list "Configure" (list "r" (string-append "branch." branch ".rebase")) '("C" "variables..."))))

(define fetch-groups '(("Fetch" ("o" "another branch") ("r" "explicit refspec")) ("Configure" ("C" "variables..."))))

(define (push! keys) (git-status-test:press! keys) (list (git-status-test:take-asked!) (last-command)))

(test "P shows the push menu, its targets naming the push-remote's branch and the upstream when set"
  (menu-shows! "P" (append (list "Push" push-arguments '("Push main to" ("p" "pushRemote, setting that") ("u" "origin/main") ("e" "elsewhere"))) push-groups))
  (git-status-test:press! "C-g"))

(test "P u pushes to the upstream with git-mode:start, saying Git finished, and the commits it pushed leave Unmerged into"
  (git-status-test:take-said!)
  (git-status-test:press! "P u")
  (check-equal? '(("push" "-v" "origin" "main:refs/heads/main") ("Git finished") ("Head:     main long" "Merge:    origin/main long") #f)
                (list (last-command) (git-status-test:take-said!) (list-head (git-status-test:status) 2) (unmerged?))))

(test "P p with no push-remote reads one, sets it and pushes; with one it pushes without asking; C-u asks again"
  (git-status-test:answer! "origin")
  (check-equal? '(("Set branch.main.pushRemote and push there (default origin): ") ("push" "-v" "origin" "refs/heads/main:refs/heads/main"))
                (push! "P p"))
  (check-equal? "origin\n" (out "config" "branch.main.pushRemote"))
  (check-equal? '() (car (push! "P p")))
  (git-status-test:answer! "origin")
  (check-equal? '("Set branch.main.pushRemote and push there (default origin): ") (car (push! "P C-u p"))))

(test "P u with no upstream reads one and pushes with --set-upstream; P e reads a remote branch and pushes there"
  (git! "repo" "checkout" "-q" "-b" "topic")
  (git-mode:refresh-repository repo)
  (git-status-test:answer! "origin/topic")
  (check-equal? '(("Set upstream of topic and push there: ") ("push" "-v" "--set-upstream" "origin" "topic:refs/heads/topic"))
                (push! "P u"))
  (check-equal? "origin/topic\n" (out "rev-parse" "--abbrev-ref" "topic@{upstream}"))
  (git-status-test:answer! "origin/elsewhere")
  (check-equal? '(("Push topic to: ") ("push" "-v" "origin" "topic:refs/heads/elsewhere")) (push! "P e")))

(test "git-remotes:push-arguments sets the switches the push menu starts with"
  (options:set! git-remotes:push-arguments '("--force-with-lease"))
  (menu-shows! "P" (append (list "Push" (cons "Arguments" (cons '("- f" "Force with lease" "*--force-with-lease") (cddr push-arguments)))
                               '("Push topic to" ("p" "pushRemote, setting that") ("u" "origin/topic") ("e" "elsewhere")))
                         push-groups))
  (git-status-test:press! "u")
  (options:unset! git-remotes:push-arguments)
  (check-equal? '("push" "-v" "--force-with-lease" "origin" "topic:refs/heads/topic") (last-command)))

(test "f shows the fetch menu; f u fetches the upstream's remote, and the commits not pulled show; f a fetches every remote; f e reads a remote"
  (git! "repo" "checkout" "-q" "main")
  (git! "" "clone" "-q" "origin-repo.git" "o")
  (git! "o" "config" "user.name" "o")
  (git! "o" "config" "user.email" "o@x")
  (git-test/repositories:write-file! "o/o.txt" "o\n")
  (git! "o" "add" "o.txt")
  (git! "o" "commit" "-qm" "Origin commit")
  (git! "o" "push" "-q")
  (git-mode:refresh-repository repo)
  (menu-shows! "f" (append '("Fetch" ("Arguments" ("- p" "Prune deleted branches" "--prune") ("- t" "Fetch all tags" "--tags") ("- F" "Force" "--force"))
                             ("Fetch from" ("p" "origin") ("u" "origin") ("e" "elsewhere") ("a" "all remotes")))
                           fetch-groups))
  (git-status-test:press! "u")
  (check-equal? '(("fetch" "origin") #t) (list (last-command) (and (member "Unpulled from origin/main (1)…" (git-status-test:status)) #t)))
  (check-equal? '(() ("fetch" "--all")) (push! "f a"))
  (git-status-test:answer! "origin")
  (check-equal? '(("Fetch remote: ") ("fetch" "origin")) (push! "f e")))

(test "F u pulls from the upstream with with-editor's environment, and buffers of files it changed are reverted"
  (git! "repo" "stash" "-q" "-u")
  (git-test/repositories:write-file! "repo/o.txt" "")
  (let ([o (files:visit (git-status-test:path "repo/o.txt"))])
    (delete-file (git-status-test:path "repo/o.txt"))
    (menu-shows! "F" (append '("Pull" ("Arguments" ("- f" "Fast-forward only" "--ff-only") ("- r" "Rebase local commits" "--rebase") ("- F" "Force" "--force"))
                               ("Pull into main from" ("p" "origin/main") ("u" "origin/main") ("e" "elsewhere")))
                             (pull-groups "main")))
    (git-status-test:take-said!)
    (git-status-test:press! "u")
    (check-equal? '(("pull" "origin" "refs/heads/main") ("Git finished") "o\n")
                  (list (last-command) (git-status-test:take-said!) (document:text (buffers:document o))))))

(test "a pull that merges opens MERGE_MSG, and C-c C-c makes the merge commit"
  (git-test/repositories:write-file! "o/o.txt" "o\nagain\n")
  (git! "o" "commit" "-qam" "Origin again")
  (git! "o" "push" "-q")
  (git-test/repositories:write-file! "repo/local.txt" "l\n")
  (git! "repo" "add" "local.txt")
  (git! "repo" "commit" "-qm" "local")
  (git! "repo" "config" "pull.rebase" "false")
  (test-user:press! "F u")
  (git-status-test:wait-until-shown "MERGE_MSG")
  (git-status-test:press! "C-c C-c")
  (check-equal? "Merge branch 'main' of ../origin-repo\n" (out "log" "-1" "--format=%s"))
  (check-equal? (out "rev-parse" "HEAD^2") (out "rev-parse" "origin/main")))

(test "F p pulls from the push-remote; F e from a branch read; F u with no upstream reads one and sets it"
  (check-equal? '(() ("pull" "origin" "refs/heads/main")) (push! "F p"))
  (git-status-test:answer! "origin/main")
  (check-equal? '(("Pull from: ") ("pull" "origin" "refs/heads/main")) (push! "F e"))
  (git! "repo" "checkout" "-q" "-b" "lone")
  (git-status-test:answer! "origin/main")
  (check-equal? '("Set upstream of lone and pull from there: ") (car (push! "F u")))
  (check-equal? "origin/main\n" (out "rev-parse" "--abbrev-ref" "lone@{upstream}")))

(define (bare-tip repository ref) (utf8->string (git! "" "-C" repository "rev-parse" "--verify" ref)))

(define (bare-branches repository) (utf8->string (git! "" "-C" repository "for-each-ref" "--format=%(refname:lstrip=2)" "refs/heads")))

;; The menu shows before the task that reads the branch has ended.
(define (push-target!)
  (git-status-test:press! "P")
  (test-runner:wait-until (lambda () (not (equal? "Push HEAD to" (car (list-ref (transient-test:menu) 2))))))
  (let ([target (cadr (cadr (list-ref (transient-test:menu) 2)))])
    (git-status-test:press! "C-g")
    target))

(define (fork! name)
  (git! "" "init" "-q" "--bare" "-b" "main" name)
  (git! "repo" "push" "-q" (git-status-test:path name) "main")
  (git-status-test:path name))

(define (check-out! branch remote push-remote merge)
  (git! "repo" "checkout" "-q" "-b" branch "main")
  (git! "repo" "config" (string-append "branch." branch ".remote") remote)
  (git! "repo" "config" (string-append "branch." branch ".pushRemote") push-remote)
  (git! "repo" "config" (string-append "branch." branch ".merge") merge)
  (git! "repo" "commit" "-q" "--allow-empty" "-m" branch)
  (git-mode:refresh-repository repo))

(test "P p and F p go to the merge ref of a push-remote given as the address the branch merges from, which the menu names"
  (let ([fork (fork! "fork.git")])
    (git! "repo" "push" "-q" fork "main:refs/heads/theirs")
    (check-out! "pr-1" fork fork "refs/heads/theirs")
    (check-equal? (string-append "theirs at " fork) (push-target!))
    (check-equal? (list '() (list "push" "-v" fork "refs/heads/pr-1:refs/heads/theirs")) (push! "P p"))
    (check-equal? (out "rev-parse" "pr-1") (bare-tip fork "theirs"))
    (check-equal? "main\ntheirs\n" (bare-branches fork))
    (check-equal? (list '() (list "pull" fork "refs/heads/theirs")) (push! "F p"))))

(test "a push-remote given as the URL of the remote the branch merges from counts as that remote's address"
  (let ([url (car (git:output-lines (git:query repo '("remote" "get-url" "origin"))))])
    (git! "repo" "push" "-q" "origin" "main:refs/heads/shared")
    (check-out! "mine" "origin" url "refs/heads/shared")
    (check-equal? (list '() (list "push" "-v" url "refs/heads/mine:refs/heads/shared")) (push! "P p"))))

(test "a push-remote given as the address of another repository takes the branch's own name, and the merge ref there is left alone"
  (let* ([other (fork! "other.git")] [main (bare-tip other "main")])
    (check-out! "topic-2" "origin" other "refs/heads/main")
    (check-equal? (string-append "topic-2 at " other) (push-target!))
    (check-equal? (list '() (list "push" "-v" other "refs/heads/topic-2:refs/heads/topic-2")) (push! "P p"))
    (check-equal? main (bare-tip other "main"))
    (check-equal? (out "rev-parse" "topic-2") (bare-tip other "topic-2"))))

(test "a push-remote given as a remote's name takes the branch's own name, whatever it merges"
  (check-out! "named" "origin" "origin" "refs/heads/main")
  (check-equal? (list '() (list "push" "-v" "origin" "refs/heads/named:refs/heads/named")) (push! "P p"))
  (git-status-test:answer! "origin")
  (check-equal? '("Set branch.named.pushRemote and push there (default origin): ") (car (push! "P C-u p")))
  (git! "repo" "checkout" "-q" "main"))

(test "F p pulls the ref a branch merges when its push-remote can take no push and the ref is no branch, which the menu names"
  (git! "repo" "push" "-q" "origin" "main:refs/pull/9/head")
  (check-out! "pr-9" "origin" "nothing-to-push-to" "refs/pull/9/head")
  (git-status-test:press! "F")
  (test-runner:wait-until (lambda () (equal? "Pull into pr-9 from" (car (list-ref (transient-test:menu) 2)))))
  (check-equal? '("p" "refs/pull/9/head of origin") (cadr (list-ref (transient-test:menu) 2)))
  (git-status-test:press! "C-g")
  (check-equal? (list '() (list "pull" "origin" "refs/pull/9/head")) (push! "F p"))
  (check-equal? (list '() (list "push" "-v" "nothing-to-push-to" "refs/heads/pr-9:refs/heads/pr-9")) (push! "P p"))
  (git! "repo" "config" "branch.pr-9.merge" "refs/heads/main")
  (check-equal? (list '() (list "pull" "nothing-to-push-to" "refs/heads/pr-9")) (push! "F p"))
  (git! "repo" "checkout" "-q" "main"))

(test "git-remotes:pull-arguments sets the switches the pull menu starts with, and a pull adds --rebase when branch.BRANCH.rebase is true"
  (git! "repo" "checkout" "-q" "main")
  (options:set! git-remotes:pull-arguments '("--ff-only"))
  (git! "repo" "config" "branch.main.rebase" "true")
  (menu-shows! "F" (append '("Pull" ("Arguments" ("- f" "Fast-forward only" "*--ff-only") ("- r" "Rebase local commits" "--rebase") ("- F" "Force" "--force"))
                             ("Pull into main from" ("p" "origin/main") ("u" "origin/main") ("e" "elsewhere")))
                           (pull-groups "main")))
  (git-status-test:press! "u")
  (options:unset! git-remotes:pull-arguments)
  (git! "repo" "config" "--unset" "branch.main.rebase")
  (check-equal? '("pull" "--ff-only" "--rebase" "origin" "refs/heads/main") (last-command)))

(test "a failure says Git error with git's last fatal or error line, and the status buffer shows it"
  (git! "repo" "remote" "set-url" "origin" "/nowhere")
  (git-status-test:take-said!)
  (git-status-test:press! "f u")
  (check-equal? '(("Git error: Could not read from remote repository. [Type $ for details]")
                  "GitError! Could not read from remote repository.  [Type $ for details]")
                (list (git-status-test:take-said!) (car (git-status-test:status)))))

(test "keys work while a command runs, and C-g does not stop it"
  (git-test/repositories:write-file! "repo/.git/hooks/pre-push" "#!/bin/sh\nsleep 1\n")
  (git-test/repositories:run! "repo" "chmod" "+x" ".git/hooks/pre-push")
  (git! "repo" "remote" "set-url" "origin" "../origin-repo.git")
  (test-user:press! "P u")
  (test-runner:wait-until (lambda () (git:running repo)))
  (test-user:press! "C-g n")
  (check (git:command? (git:running repo)))
  (git-status-test:settle!)
  (check-equal? '(0 ("push" "-v" "origin" "main:refs/heads/main"))
                (list (git:command-exit (car (reverse (git:commands repo)))) (last-command))))

(test "a menu shown in another repository shows placeholders until its branch is read, never the last menu's branch"
  (menu-shows! "P" (append (list "Push" push-arguments '("Push main to" ("p" "origin/main") ("u" "origin/main") ("e" "elsewhere"))) push-groups))
  (git-status-test:press! "C-g")
  (git! "" "init" "-q" "-b" "side" "side")
  (git! "side" "-c" "user.name=s" "-c" "user.email=s@x" "commit" "-q" "--allow-empty" "-m" "one")
  (git-status:show (git:find-repository (git-status-test:path "side")))
  (git-status-test:settle!)
  (test-user:press! "P")
  (check-equal? '("Push HEAD to" ("p" "pushRemote, setting that") ("u" "@{upstream}, creating it") ("e" "elsewhere"))
                (list-ref (transient-test:menu) 2))
  (test-runner:wait-until (lambda () (equal? "Push side to" (car (list-ref (transient-test:menu) 2)))))
  (check-equal? '("Push side to" ("p" "pushRemote, setting that") ("u" "@{upstream}, creating it") ("e" "elsewhere"))
                (list-ref (transient-test:menu) 2))
  (git-status-test:press! "C-g"))
