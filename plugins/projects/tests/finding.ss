(import (tuna) (test) (test-remote) (test-runner) (hooks) (options) (tables) (timers) (jobs) (web) (projects) (projects-test trees))

(define (violation thunk)
  (guard (c [(assertion-violation? c) (list (condition-who c) (condition-message c))])
    (thunk)
    'no-violation))

(projects-test/trees:make!)
(projects-test/trees:run! "src/app-wt" "git" "-c" "protocol.file.allow=always" "submodule" "update" "-q" "--init")
(projects-test/trees:run! "src" "git" "clone" "-q" "--bare" "app" "bare.git")
(projects-test/trees:run! "src/bare.git" "git" "worktree" "add" "-q" "--detach" (projects-test/trees:path "src/bare-wt"))
(projects-test/trees:run! "src" "git" "clone" "-q" "app" "short")
(projects-test/trees:run! "src/short" "git" "worktree" "add" "-q" "--detach" (projects-test/trees:path "src/short-wt"))
(projects-test/trees:run! "src" "rm" "-r" "short")
(projects-test/trees:write-file! "notes/gem/a.gemspec" "")

(define (check-finding where path)
  (define (root-of folder)
    (let ([project (projects:find (path folder))])
      (and project (projects:root project))))
  (define-syntax test-there
    (syntax-rules ()
      [(_ name body1 body2 ...) (test (string-append name where) body1 body2 ...)]))

  (test-there "projects:find gives the project of the nearest folder holding .git, .svn, .bzr or .hg, its root ending in /"
    (check-equal? (map path '("src/app/" "src/app/" "src/app/" "hg-thing/"))
      (map root-of '("src/app" "src/app/lib/deep" "src/app/lib/deep/" "hg-thing/sub")))
    (check-equal? #f (root-of "notes/proj")))

  (test-there "a git submodule belongs to the project of the repository holding it, through any depth; a worktree is a project of its own"
    (check-equal? (map path '("src/app/" "src/app/" "src/app-wt/"))
      (map root-of '("src/app/libs/lib" "src/app/libs/lib/vendor/inner" "src/app-wt/lib"))))

  (test-there "a submodule of a worktree belongs to the worktree's project"
    (check-equal? (path "src/app-wt/") (root-of "src/app-wt/libs/lib")))

  (test-there "a worktree of a submodule is a project of its own, outside the repository that holds the submodule and inside it"
    (check-equal? (map path '("src/lib-wt/" "src/app/build/lib-wt/"))
      (map root-of '("src/lib-wt/vendor" "src/app/build/lib-wt"))))

  (test-there "projects:linked-worktree gives a worktree's folder and the folder its repository was first checked out in, a submodule's too"
    (check-equal? (map (lambda (names) (cons (path (car names)) (path (cdr names))))
                       '(("src/app-wt/" . "src/app/") ("src/lib-wt/" . "src/app/libs/lib/") ("src/app/build/lib-wt/" . "src/app/libs/lib/")))
      (map (lambda (folder) (projects:linked-worktree (path folder))) '("src/app-wt/lib" "src/lib-wt" "src/app/build/lib-wt/")))
    (check-equal? '(#f #f #f #f)
      (projects:linked-worktree (map path '("src/app/lib" "src/app/libs/lib" "notes/proj" "no/such/folder")))))

  (test-there "a worktree of a bare repository, which has no main folder, and one whose repository is gone are no linked worktrees, and still projects"
    (check-equal? '(#f #f) (projects:linked-worktree (map path '("src/bare-wt" "src/short-wt"))))
    (check-equal? (map path '("src/bare-wt/" "src/short-wt/")) (map root-of '("src/bare-wt" "src/short-wt"))))

  (test-there "with projects:merge-submodules? off, a submodule is a project of its own"
    (options:with ([projects:merge-submodules? #f])
      (check-equal? (map path '("src/app/libs/lib/" "src/app/libs/lib/vendor/inner/"))
        (map root-of '("src/app/libs/lib" "src/app/libs/lib/vendor/inner")))))

  (test-there "an extra root marker makes its folder a root, inside a repository or outside any"
    (options:with ([projects:extra-root-markers (list "go.mod" ".project")])
      (check-equal? (map path '("src/app/pkg/" "src/app/" "notes/proj/"))
        (map root-of '("src/app/pkg" "src/app/lib" "notes/proj")))))

  (test-there "an extra root marker is a whole name, so a pattern such as *.gemspec makes no root"
    (options:with ([projects:extra-root-markers (list "*.gemspec")])
      (check-equal? #f (root-of "notes/gem"))))

  (test-there "asked about several folders, projects:find gives each its answer, in their order"
    (check-equal? (list (path "hg-thing/") #f (path "src/app/") (path "hg-thing/") (path "hg-thing/"))
      (map (lambda (project) (and project (projects:root project)))
           (projects:find (map path '("hg-thing/sub" "notes" "src/app/lib" "hg-thing/sub/" "hg-thing/sub")))))
    (check-equal? '() (projects:find '())))

  (test-there "projects:holds-folder? takes a folder or several"
    (let ([app (projects:find (path "src/app"))])
      (check-equal? #t (projects:holds-folder? app (path "src/app/lib")))
      (check-equal? '(#t #t #f #f) (projects:holds-folder? app (map path '("src/app" "src/app/libs/lib/" "src/app-wt" "src")))))))

(check-finding "" projects-test/trees:path)
(check-finding ", on another computer" (lambda (name) (test-remote:there (projects-test/trees:path name))))

(test "folders on two computers are each found on their own"
  (let ([here (projects-test/trees:path "src/app/")])
    (check-equal? (list here (test-remote:there here) here)
      (map projects:root (projects:find (list here (test-remote:there here) (projects-test/trees:path "src/app/lib")))))))

(test "a computer that no plugin reaches raises, for one folder and among others"
  (for-each
    (lambda (folder)
      (check-equal? '(jobs:start "no plugin reaches this computer") (violation (lambda () (projects:find folder)))))
    (list "/no:box:/src" (list (projects-test/trees:path "src") "/no:box:/src"))))

(test "projects:found answers at once with what projects:find last answered, and asks when nothing did"
  (let ([folder (projects-test/trees:path "hg-thing/sub/deep")] [asked '()])
    (define (noting folders) (set! asked (append asked folders)) (map (lambda (f) #f) folders))
    (define (root) (let ([p (projects:found folder)]) (and p (projects:root p))))
    (hooks:add! projects:finders noting)
    (check-equal? '(#f #f) (list (root) (root)))
    (test-runner:wait-until root)
    (check-equal? (projects-test/trees:path "hg-thing/") (root))
    (check-equal? (list (string-append folder "/")) asked)
    (hooks:remove! projects:finders noting)
    (projects:find (projects-test/trees:path "src/app/pkg"))
    (check-equal? (projects-test/trees:path "src/app/") (projects:root (projects:found (projects-test/trees:path "src/app/pkg/"))))
    (check-raises assertion-violation? (projects:found "src/app"))))

(test "a finder is given the folders no earlier one answered, each once, all together"
  (let* ([given #f]
         [notes-finder (lambda (folders)
                         (set! given folders)
                         (map (lambda (folder)
                                (and (string=? folder (projects-test/trees:path "notes/")) (projects:make-project folder projects:list-with-find)))
                              folders))]
         [later (lambda (folders) (set! given (list given folders)) (map (lambda (folder) #f) folders))])
    (hooks:add! projects:finders notes-finder)
    (hooks:add! projects:finders later 5)
    (let ([found (projects:find (map projects-test/trees:path '("notes" "src/app" "notes/")))])
      (hooks:remove! projects:finders notes-finder)
      (hooks:remove! projects:finders later)
      (check-equal? (map projects-test/trees:path '("notes/" "src/app/" "notes/")) (map projects:root found))
      (check-equal? (map projects-test/trees:path '("notes/" "src/app/")) (list-sort string<? (car given)))
      (check-equal? (list (projects-test/trees:path "src/app/")) (cadr given))))
  (check-equal? #f (projects:find (projects-test/trees:path "notes"))))

(test "a finder that raises ends the search with its condition"
  (let ([failing (lambda (folders) (error 'failing-finder "no answer"))])
    (hooks:add! projects:finders failing)
    (let ([raised (guard (c [(error? c) (condition-who c)]) (projects:find (projects-test/trees:path "src/app")))])
      (hooks:remove! projects:finders failing)
      (check-equal? 'failing-finder raised))))

(test "what code passes is checked"
  (for-each
    (lambda (answer)
      (let ([finder (lambda (folders) answer)])
        (hooks:add! projects:finders finder)
        (let ([raised (guard (c [(assertion-violation? c) c]) (projects:find (projects-test/trees:path "src")))])
          (hooks:remove! projects:finders finder)
          (check-equal? "a finder returned no list with a project or #f for each folder" (condition-message raised))
          (check-equal? (list finder answer) (condition-irritants raised)))))
    '(yes #f () (yes) (#f #f)))
  (check-equal? '(projects:find "not an absolute path") (violation (lambda () (projects:find "src/app"))))
  (check-equal? '(projects:find "not a list of absolute paths") (violation (lambda () (projects:find '("/src" "src/app")))))
  (check-equal? '(projects:linked-worktree "not an absolute path") (violation (lambda () (projects:linked-worktree "src/app"))))
  (check-equal? '(projects:try-vc "not a list of absolute paths") (violation (lambda () (projects:try-vc "/src/app"))))
  (check-equal? '(projects:make-project "not an absolute path")
    (violation (lambda () (projects:make-project "~/app" projects:list-with-git))))
  (check-equal? '(projects:make-project "not a procedure") (violation (lambda () (projects:make-project (projects-test/trees:path "") 'git))))
  (check-equal? '(projects:root "not a project") (violation (lambda () (projects:root 'app))))
  (check (not (projects:project? 'app)))
  (check-raises assertion-violation? (options:set! projects:extra-root-markers (list "a/b"))))

;; A client's commands alone have a limit.
(define client (web:open-client void void))
(web:set-quit-test! client (lambda (item) (equal? '("type" . "quit") (car item))))

(tables:set! web:input-handlers "quit" (lambda (client item) (void)))

(define searches 0)

(define (as-command thunk)
  (let ([result #f])
    (tables:set! web:input-handlers "find" (lambda (client item) (set! result (guard (c [(message-condition? c) (condition-message c)] [(cancelled? c) 'quit]) (thunk)))))
    (web:post-input! client '(("type" . "find")))
    (lambda () (test-runner:wait-until (lambda () result)) result)))

(define (find-hg-thing) (as-command (lambda () (projects:root (projects:find (projects-test/trees:path "hg-thing/sub"))))))

(define (count-searches next . arguments)
  (when (= 5 (length arguments)) (set! searches (+ searches 1)))
  (apply next arguments))

(define too-slow "no answer in 0.1 s")

(define (check-left-search name give-up wait)
  (test name
    (options:set! web:answer-seconds .1)
    (projects-test/trees:finding-slowly .6
      (lambda ()
        (advice-add! jobs:start count-searches)
        (set! searches 0)
        (give-up)
        (wait)
        (options:set! web:answer-seconds 5)
        (check-equal? (projects-test/trees:path "hg-thing/") ((find-hg-thing)))
        (check-equal? 1 searches)
        (check-equal? (projects-test/trees:path "hg-thing/") ((find-hg-thing)))
        (check-equal? 2 searches)
        (advice-remove! jobs:start count-searches)))
    (options:unset! web:answer-seconds)))

(define (pass-the-limit) (test-runner:reports-during (lambda () (check-equal? too-slow ((find-hg-thing))))))

(check-left-search "a search a command gave up on is joined by the next that asks the same, and only by that one" pass-the-limit void)

(check-left-search "its answer that came late is used, once" pass-the-limit (lambda () (timers:sleep 1)))

(check-left-search "a search ended by C-g goes on too"
  (lambda ()
    (options:set! web:answer-seconds 5)
    (let ([ended (find-hg-thing)])
      (test-runner:wait-for-batch)
      (web:post-input! client '(("type" . "quit")))
      (check-equal? 'quit (ended))))
  void)

(test "with other marks it is another question; what a draw or a task asks takes over no search, and none that no command gave up on is used again"
  (options:set! web:answer-seconds .1)
  (projects-test/trees:finding-slowly .6
    (lambda ()
      (pass-the-limit)
      (options:set! web:answer-seconds 5)
      (advice-add! jobs:start count-searches)
      (set! searches 0)
      (options:with ([projects:extra-root-markers (list "b.txt")])
        (check-equal? (projects-test/trees:path "hg-thing/sub/") (projects-test/trees:root-of "hg-thing/sub")))
      (check-equal? 1 searches)
      (projects-test/trees:root-of "hg-thing/sub")
      (check-equal? 2 searches)
      ((find-hg-thing))
      (check-equal? 2 searches)
      ((find-hg-thing))
      (check-equal? 3 searches)
      (advice-remove! jobs:start count-searches)))
  (options:unset! web:answer-seconds))

(define older? (eval-in-module '%older? '(projects)))

(define (a-minute-later next time seconds) (or (= seconds 60) (next time seconds)))

(test "a search that hangs is joined for a minute, and stops no command after it"
  (options:set! web:answer-seconds .1)
  (projects-test/trees:finding-slowly 40 pass-the-limit)
  (pass-the-limit)
  (options:set! web:answer-seconds 5)
  (advice-add! older? a-minute-later)
  (check-equal? (projects-test/trees:path "hg-thing/") ((find-hg-thing)))
  (advice-remove! older? a-minute-later)
  (options:unset! web:answer-seconds))

(test "projects:found asks about all the folders it does not know in one question, and not again while it runs"
  (let ([folders (map projects-test/trees:path '("notes/x" "src/app/y" "notes/x" "hg-thing/z"))])
    (projects-test/trees:finding-slowly .3
      (lambda ()
        (advice-add! jobs:start count-searches)
        (set! searches 0)
        (check-equal? '(#f #f #f #f) (projects:found folders))
        (check-equal? '(#f #f #f #f) (projects:found folders))
        (test-runner:wait-until (lambda () (cadr (projects:found folders))))
        (check-equal? 1 searches)
        (advice-remove! jobs:start count-searches)))
    (check-equal? (list #f (projects-test/trees:path "src/app/") #f (projects-test/trees:path "hg-thing/"))
      (map (lambda (p) (and p (projects:root p))) (projects:found folders)))))

(test "projects:found learns of a project made since, once its answer is 5 s old"
  (projects-test/trees:write-file! "later/deep/a.txt" "")
  (let ([folder (projects-test/trees:path "later/deep")])
    (check-equal? #f (projects:find folder))
    (projects-test/trees:write-file! "later/.hg/store" "")
    (check-equal? #f (projects:found folder))
    (test-runner:wait-until (lambda () (projects:found folder)))
    (check-equal? (projects-test/trees:path "later/") (projects:root (projects:found folder)))))
