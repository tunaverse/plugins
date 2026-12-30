#!tuna
(import (tuna) (test) (test-user) (test-runner) (git) (git-status) (git-mode) (ui) (ui-test)
        (buffers) (views) (layout) (document) (options) (hooks) (kill-ring)
        (git-forge) (git-forge model) (git-forge store) (git-forge auth) (tables) (forges)
        ;; After git-forge, whose imports set where messages go.
        (git-status-test) (git-forge-test github) (git-forge-test repositories))

(define (path name) (string-append (getenv "HOME") "/" name))

(define git git-forge-test/repositories:run!)

(git-forge-test/github:install-gh!)
(git-forge-test/github:start!)
;; Named, so it is a host to ask also while gh is signed out or missing.
(tables:set! forges:forges 'test (forges:forge (forges:kind github) '("github.example") #f))

(define seed (git-forge-test/repositories:forge! "octo/widget" "forker/widget"))

(define base (git seed "rev-parse" "main"))

(define folder (git-forge-test/repositories:clone! "octo/widget" (path "clone")))

(git folder "switch" "-q" "-c" "fix")

(define head (git-forge-test/repositories:commit! folder "button" "one\ntwo\nthree\nfour\nfive\n"))

(git folder "push" "-q" "-u" "origin" "fix")
(git folder "push" "-q" "origin" "HEAD:refs/pull/2/head" "HEAD:refs/heads/fix-2")

(define repo (git:find-repository folder))

(define (replaced s old new)
  (let ([n (string-length s)] [m (string-length old)])
    (let loop ([i 0] [start 0] [acc '()])
      (cond
        [(> (+ i m) n) (apply string-append (reverse (cons (substring s start n) acc)))]
        [(string=? old (substring s i (+ i m))) (loop (+ i m) (+ i m) (cons* new (substring s start i) acc))]
        [else (loop (+ i 1) start acc)]))))

(define (answer-file name)
  (call-with-input-file (string-append (path-parent (module-file '(git-forge-test github))) "/answers/" name ".json")
    get-string-all))

;; The recorded commits become the clone's, so a diff of them can be made.
(define (real name)
  (replaced (replaced (answer-file name) (make-string 40 #\a) base) (make-string 40 #\b) head))

(define (answers!)
  (git-forge-test/github:reset!)
  (git-forge-test/github:sign-in!)
  (git-forge-test/github:answer! '("pullRequests(states: OPEN") "pulls")
  (git-forge-test/github:answer! '("issues(states: OPEN") "issues")
  (git-forge-test/github:answer! '("search(query: $search") "search")
  (git-forge-test/github:route! '("pullRequests(headRefName: $branch") (real "branch"))
  (git-forge-test/github:route! '("issueOrPullRequest")
    (replaced (real "topic") "\"Renames it.\"" "\"Renames it, as #7 asks. Thanks @grace.<!-- the template -->\\n\\n---\\n\\nDone.\""))
  (git-forge-test/github:answer! '("issueOrPullRequest" "\"number\":7") "issue")
  (git-forge-test/github:answer! '("timelineItems(first: 100, after: $after" "\"after\":\"TL1\"") "timeline-2")
  (git-forge-test/github:route! '("reviewThreads(first: 100, after: $after)" "\"after\":\"TH1\"") (real "threads-2"))
  (git-forge-test/github:answer! '("comments(first: 100, after: $after)" "\"after\":\"TC1\"" "\"id\":\"T_1\"") "thread-comments-2")
  (git-forge-test/github:route! '("commits(first: 100, after: $after)" "\"after\":\"CO1\"") (real "commits-2"))
  (git-forge-test/github:answer! '("contexts(first: 100, after: $after)" "\"after\":\"CH1\"" "\"number\":2") "checks-2"))

(define (asked) (length (git-forge-test/github:requests)))

(define %answered 0)

(hooks:add! git-forge:refreshed (lambda (request condition) (set! %answered (+ %answered 1))))

(define (lines) (git-status-test:status))

(define (shows? text) (exists (lambda (l) (git-status-test:contains? l text)) (lines)))

(define (wait-for text)
  (test-runner:wait-until (lambda () (shows? text)) (lambda () (lines)))
  (git-status-test:settle!))

(define (wait-answers n)
  (test-runner:wait-until (lambda () (>= %answered n)))
  (git-status-test:settle!))

(define (press! keys) (git-status-test:press! keys))

(define (go-to! text) (git-status-test:go-to! text))

(define (after line rest) (let ([tail (member line (lines))]) (and tail (list-head tail (min rest (length tail))))))

(define (forget!)
  (git-forge/store:close!)
  (when (file-exists? (git-forge/store:database-path))
    (delete-file (git-forge/store:database-path))))

(define (status!)
  (git-status:show repo)
  (git-status-test:settle!))

(define (fetch!)
  (let ([answered %answered])
    (press! "N g")
    (wait-answers (+ answered 3))))

(define (open-rename!)
  (status!)
  (wait-for "Rename the button")
  (go-to! "Rename the button")
  (press! "RET")
  (wait-for "Conversation"))

(answers!)

(test "a status buffer asks for the branch's pull request and the repository's, and draws them as they arrive"
  (status!)
  (wait-for "Issues (1)")
  (wait-for "Pull:")
  (check-equal? '("Pull:     #4 Fix, open") (after "Pull:     #4 Fix, open" 1))
  (check-equal? '("Pull requests (3)" "#2  Rename the button" "#1  Add a lamp" "More… (2 of 3 shown)" "Issues (1)…")
    (after "Pull requests (3)" 5)))

(test "within refresh-age opening and refreshing ask nothing; fetch-now asks at once"
  (let ([before (asked)])
    (press! "g")
    (status!)
    (check (shows? "Rename the button"))
    (check-equal? before (asked))
    (fetch!)
    (check-equal? (+ before 3) (asked))))

(test "with fetch-automatically off a status buffer asks nothing and draws what is saved"
  (options:with ([git-forge:fetch-automatically? #f] [git-forge:refresh-age 1])
    (let ([before (asked)])
      (status!)
      (check (shows? "Rename the button"))
      (check-equal? before (asked)))))

(test "new rows keep point where it was and what was unfolded unfolded"
  (status!)
  (wait-for "Rename the button")
  (go-to! "Issues (1)")
  (press! "TAB")
  (go-to! "Add a lamp")
  (git-forge-test/github:route! '("pullRequests(states: OPEN")
    (replaced (answer-file "pulls") "Rename the button" "Rename the big button"))
  (fetch!)
  (wait-for "big button")
  (check-equal? "#1  Add a lamp" (git-status-test:point-line))
  (check (shows? "The lamp flickers"))
  (answers!)
  (fetch!))

(test "a forge that cannot be asked keeps the saved rows, with the reason above them and their age"
  (status!)
  (wait-for "Rename the")
  (git-forge-test/github:route! '() "no" 500 '())
  (fetch!)
  (check (shows? "#1  Add a lamp"))
  (wait-for "(saved ")
  (answers!)
  (fetch!)
  (test-runner:wait-until (lambda () (not (shows? "(saved "))) (lambda () (lines))))

(test "signed out shows one line that says what to run"
  (status!)
  (forget!)
  (git-forge/auth:forget-token! "github.example")
  (git-forge-test/github:sign-out!)
  (fetch!)
  (wait-for "gh auth login")
  (check-equal? 1 (length (filter (lambda (l) (git-status-test:contains? l "gh auth login")) (lines))))
  (check (not (shows? "Pull requests")))
  (answers!)
  (fetch!))

(test "a repository on no forge shows nothing of one"
  (git (path "") "init" "-q" "plain")
  (git-forge-test/repositories:commit! (path "plain") "a" "a\n")
  (let ([before (asked)])
    (git-status:show (git:find-repository (path "plain")))
    (git-status-test:settle!)
    (check (not (shows? "gh ")))
    (check (not (shows? "Pull")))
    (check-equal? before (asked))))

(test "RET on a row shows the page, which names state, branches, checks, commits, the conversation and the threads"
  (open-rename!)
  (check-equal? "*git-forge: octo/widget#2*" (git-status-test:shown-buffer))
  (check-equal? '("#2 Rename the button" "Repository: octo/widget" "State:     Open") (list-head (lines) 3))
  (check (shows? "Branch:    main ← fix-2"))
  (check (shows? "Renames it, as #7 asks. Thanks @grace."))
  (check (not (shows? "template")))
  (check (shows? "Checks (3, 1 failed, 1 pending)"))
  (check-equal? '("✗ licence  failed  No licence" "● test  pending" "✓ build required  CI  Built")
    (after "✗ licence  failed  No licence" 3))
  (check (shows? "Review threads (2, 1 unresolved)"))
  (check (shows? "lamp:4  outdated  resolved  1 comment…")))

(test "RET on a thread goes to its line in the pull request's diff, and a thread whose line is gone says so"
  (open-rename!)
  (go-to! "button:4")
  (press! "RET")
  (check-equal? "*git-diff: clone #2 Rename the button*" (git-status-test:shown-buffer))
  (check-equal? "+four" (git-status-test:point-line))
  (open-rename!)
  (go-to! "lamp:4")
  (git-status-test:take-said!)
  (press! "RET")
  (check (member "The line of lamp this thread was on is gone from the diff" (git-status-test:take-said!))))

(test "RET on a commit shows it, and on a check opens its web page"
  (open-rename!)
  (go-to! "Name it")
  (press! "RET")
  (check (shows? "+four"))
  (open-rename!)
  (go-to! "licence")
  (test-user:take-page-calls!)
  (press! "RET")
  (check (exists (lambda (call) (equal? "tunaOpen" (car call))) (test-user:take-page-calls!))))

(test "C-c C-o and C-c C-w take the address of the pull request at point, else of the page"
  (status!)
  (wait-for "Rename the")
  (go-to! "Add a lamp")
  (test-user:take-page-calls!)
  (press! "C-c C-o")
  (check-equal? '("https://github.example/octo/widget/pull/1")
    (map cdr (filter (lambda (call) (equal? "tunaOpen" (car call))) (test-user:take-page-calls!))))
  (open-rename!)
  (go-to! "Repository:")
  (press! "C-c C-w")
  (check-equal? "https://github.example/octo/widget/pull/2" (kill-ring:text (kill-ring:current))))

(test "a number in drawn text opens that page"
  (open-rename!)
  (let* ([b (views:buffer (git-status-test:view))]
         [link (find (lambda (e) (equal? "#7" (test-user:element-text e)))
                 (test-user:elements (git-status-test:drawn) "ui-link"))])
    (test-user:click-element! link)
    (git-status-test:settle!)
    (wait-for "It does.")
    (check-equal? "*git-forge: octo/widget#7*" (git-status-test:shown-buffer))))

(test "the lists show what waits for you across repositories, and a repository with no clone opens its page but not its diff"
  (git-forge-test/github:route! '("search(query: $search")
    (replaced (replaced (answer-file "search") "octo/widget" "other/thing") "octo/widget" "other/thing"))
  (status!)
  (press! "N l")
  (wait-for "Assigned to me")
  (check (shows? "other/thing#2  Rename the button"))
  (go-to! "other/thing#2")
  (press! "RET")
  (wait-for "Conversation")
  (check-equal? "*git-forge: other/thing#2*" (git-status-test:shown-buffer))
  (check-equal? '((git-forge:diff-pull "Tuna knows no clone of other/thing; clone it first"))
    (git-status-test:press-reporting! "N d"))
  (answers!))

(test "the menu checks out the pull request at point, in a new worktree or here"
  (open-rename!)
  (git-status-test:answer! (path "widget-fix-2"))
  (press! "N w")
  (check-equal? "*git: widget-fix-2*" (git-status-test:shown-buffer))
  (check-equal? "fix-2" (git (path "widget-fix-2") "branch" "--show-current"))
  (status!)
  (wait-for "Rename the")
  (go-to! "Rename the")
  (git folder "worktree" "remove" (path "widget-fix-2"))
  (git-status-test:take-said!)
  (git-status-test:take-asked!)
  (press! "N c")
  (check (member (string-append "Checked out #2 as fix-2 in " folder) (git-status-test:take-said!)))
  (check-equal? '() (git-status-test:take-asked!))
  (check-equal? "fix-2" (git folder "branch" "--show-current")))

(define (lists!)
  (status!)
  (wait-for "Rename the")
  (press! "N l")
  (wait-for "Assigned to me")
  (go-to! "octo/widget#2"))

(test "from the lists or a page opened from them a checkout names the clone and asks, and does nothing on no"
  (git folder "switch" "-q" "main")
  (lists!)
  (git-status-test:take-asked!)
  (git-status-test:answer! #f)
  (press! "N c")
  (check-equal? (list (string-append "Check out #2 in " folder "?")) (git-status-test:take-asked!))
  (check-equal? "main" (git folder "branch" "--show-current"))
  (press! "RET")
  (wait-for "Conversation")
  (git-status-test:answer! #t)
  (git-status-test:take-said!)
  (press! "N c")
  (check (member (string-append "Checked out #2 as fix-2 in " folder) (git-status-test:take-said!)))
  (check-equal? "fix-2" (git folder "branch" "--show-current")))

(test "with several clones a checkout from the lists lets you choose one"
  (git folder "switch" "-q" "main")
  (let ([other (git-forge-test/repositories:clone! "octo/widget" (path "other-clone"))])
    (git-status:show (git:find-repository other))
    (git-status-test:settle!)
    (lists!)
    (git-status-test:take-asked!)
    (options:set! ask:choice-reader git-status-test:choice-answer)
    (git-status-test:answer! other)
    (git-status-test:take-said!)
    (press! "N c")
    (check-equal? '("Check out #2 in: ") (git-status-test:take-asked!))
    (check (member (string-append "Checked out #2 as fix-2 in " other) (git-status-test:take-said!)))
    (check-equal? '("main" "fix-2") (list (git folder "branch" "--show-current") (git other "branch" "--show-current")))))

(define (page-calls-to kind)
  (map cdr (filter (lambda (call) (equal? kind (car call))) (test-user:take-page-calls!))))

(test "in a diff git-forge opened the commands take its pull request, and a checkout there asks when its clone was not yours"
  (open-rename!)
  (press! "N d")
  (git-status-test:take-asked!)
  (test-user:take-page-calls!)
  (press! "N o")
  (check-equal? '() (git-status-test:take-asked!))
  (check-equal? '("https://github.example/octo/widget/pull/2") (page-calls-to "tunaOpen"))
  (lists!)
  (git-status-test:answer! folder)
  (git-status-test:take-asked!)
  (press! "N d")
  (press! "N c")
  (check-equal? '("Check out #2 in: ") (git-status-test:take-asked!))
  (git folder "switch" "-q" "main"))

(define no-pulls
  "{\"data\":{\"repository\":{\"list\":{\"totalCount\":0,\"pageInfo\":{\"hasNextPage\":false,\"endCursor\":null},\"nodes\":[]}}}}")

(define (candidates-of keys answer)
  (let ([seen #f] [reader (ask:line-with-candidates-reader)])
    (options:set! ask:line-with-candidates-reader
      (lambda (question candidates default)
        (set! seen (cons question (if (procedure? candidates) (candidates "") candidates)))
        answer))
    (press! keys)
    (options:set! ask:line-with-candidates-reader reader)
    seen))

(define lamp "pull/1\",\"state\":\"OPEN\",\"isDraft\":true,\"createdAt\":\"2030-03-01T09:00:00Z\",\"updatedAt\":\"")

(test "asked for a pull request, the latest comes first, and a diff or a checkout offers pull requests alone"
  (git-forge-test/github:route! '("pullRequests(headRefName: $branch" "\"branch\":\"main\"") no-pulls)
  (git-forge-test/github:route! '("pullRequests(states: OPEN")
    (replaced (answer-file "pulls") (string-append lamp "2030-03-02T10:20:30Z") (string-append lamp "2030-04-01T09:00:00Z")))
  (git-forge-test/github:route! '("search(query: $search")
    (replaced (answer-file "search") "2030-02-03T09:00:00Z" "2030-05-01T09:00:00Z"))
  (let* ([host (git-forge/model:make-host 'github "github.example")]
         [widget (git-forge/model:make-repository host "octo" "widget")])
    (git folder "switch" "-q" "main")
    (for-each git-forge:refresh
      (cons* (git-forge:branch-pull repo "main") (git-forge:pulls widget) (git-forge:dashboard host))))
  (status!)
  (go-to! "Head:")
  (let ([asked (candidates-of "N d" "#2")])
    (check-equal? "Pull request: " (car asked))
    (check-equal? '("octo/widget#1  Add a lamp" "octo/widget#2  Rename the button") (cdr asked)))
  (status!)
  (go-to! "Head:")
  (let ([asked (candidates-of "N v" "#7")])
    (check-equal? "Pull request or issue: " (car asked))
    (check-equal? '("octo/widget#7  The lamp flickers" "octo/widget#1  Add a lamp" "octo/widget#2  Rename the button")
      (cdr asked)))
  (answers!)
  (git folder "switch" "-q" "fix")
  (status!)
  (fetch!))

(test "a check with no web page says so"
  (git-forge-test/github:route! '("issueOrPullRequest")
    (replaced (real "topic") "\"detailsUrl\":\"https://ci.example/1\"" "\"detailsUrl\":null"))
  (open-rename!)
  (wait-for "build")
  (go-to! "build")
  (check (exists (lambda (report) (git-status-test:contains? (cadr report) "no web page"))
           (git-status-test:press-reporting! "RET")))
  (answers!))

(test "an @name in drawn text opens the person's web page"
  (open-rename!)
  (let ([link (find (lambda (e) (equal? "@grace" (test-user:element-text e)))
                (test-user:elements (git-status-test:drawn) "ui-link"))])
    (test-user:take-page-calls!)
    (test-user:click-element! link)
    (git-status-test:settle!)
    (check (exists (lambda (call) (equal? "tunaOpen" (car call))) (test-user:take-page-calls!)))))

(test "without gh one line says to install it and sign in"
  (status!)
  (forget!)
  (git-forge/auth:forget-token! "github.example")
  (options:set! git-forge/auth:gh-program (path "no-gh"))
  (fetch!)
  (wait-for "install it and run gh auth login")
  (check (not (shows? "Pull requests")))
  (options:unset! git-forge/auth:gh-program)
  (answers!)
  (fetch!))

(test "a command with no pull request at point, of a page or of the branch asks, with completion over the saved ones"
  (git-forge-test/github:route! '("pullRequests(headRefName: $branch" "\"branch\":\"main\"") no-pulls)
  (git folder "switch" "-q" "main")
  (status!)
  (go-to! "Head:")
  (git-status-test:take-asked!)
  (git-status-test:answer! "#7")
  (press! "N v")
  (wait-for "It does.")
  (check-equal? "*git-forge: octo/widget#7*" (git-status-test:shown-buffer))
  (check (member "Pull request or issue: " (git-status-test:take-asked!))))

(test "RET on the row below a list brings its next rows"
  (git-forge-test/github:answer! '("pullRequests(states: OPEN" "\"after\":\"P1\"") "pulls-2")
  (status!)
  (wait-for "More… (2 of 3 shown)")
  (go-to! "More…")
  (press! "RET")
  (wait-for "Older work")
  (check (not (shows? "More…"))))
