#!tuna
(import (tuna) (test) (test-user) (test-runner) (git) (git-status) (git-mode) (ui) (ui-test)
        (buffers) (views) (layout) (document) (options) (hooks) (ask) (json) (sqlite) (git-forge failure)
        (git-forge) (git-forge model) (git-forge store) (git-forge drafts) (tables) (forges) (commands) (keys) (ending)
        ;; After git-forge, whose imports set where messages go.
        (git-status-test) (git-forge-test github) (git-forge-test repositories))

(define (path name) (string-append (getenv "HOME") "/" name))

(define git git-forge-test/repositories:run!)

(git-forge-test/github:install-gh!)
(git-forge-test/github:start!)
(tables:set! forges:forges 'test (forges:forge (forges:kind github) '("github.example") #f))
(options:set! ask:multiple-choice-reader git-status-test:multiple-choice-answer)

(define seed (git-forge-test/repositories:forge! "octo/widget" "forker/widget"))

(define base (git seed "rev-parse" "main"))

(define folder (git-forge-test/repositories:clone! "octo/widget" (path "clone")))

(git folder "switch" "-q" "-c" "fix")

(define head (git-forge-test/repositories:commit! folder "button" "one\ntwo\nthree\nfour\nfive\n"))

(git folder "push" "-q" "-u" "origin" "fix")
(git folder "push" "-q" "origin" "HEAD:refs/pull/2/head" "HEAD:refs/heads/fix-2")

(define repo (git:find-repository folder))

(define place '(github "github.example" "octo" "widget"))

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

(define (real name)
  (replaced (replaced (answer-file name) (make-string 40 #\a) base) (make-string 40 #\b) head))

(define (with alist . entries)
  (append (remp (lambda (e) (assoc (car e) entries)) alist) entries))

(define (member-of object . keys)
  (fold-left (lambda (o key) (cdr (assoc key o))) object keys))

(define (connection nodes)
  `(("pageInfo" . (("hasPreviousPage" . #f) ("startCursor" . null))) ("nodes" . ,(list->vector nodes))))

(define (posted id body time . more)
  (apply with `(("id" . ,id) ("createdAt" . ,time) ("body" . ,body) ("viewerDidAuthor" . #t)) more))

(define (review id body time state commit)
  (posted id body time (cons "state" state) (cons "commit" `(("oid" . ,commit)))))

(define topic-node (member-of (string->json (real "topic")) "data" "repository" "topic"))

(define (topic-answer . entries)
  (json->string `(("data" . (("repository" . (("topic" . ,(apply with topic-node entries)))))))))

;; What GitHub says as a message is about to be sent, or is looked for.
(define (look-answer at commits mine . entries)
  (apply topic-answer (cons "headRefOid" at)
    (cons "posted" (connection mine))
    (cons "after" (connection (map (lambda (c) `(("commit" . (("oid" . ,c))))) commits)))
    entries))

(define (looks! . arguments)
  (git-forge-test/github:route! '("query Look(") (apply look-answer arguments)))

(define comment-done "{\"data\":{\"addComment\":{\"commentEdge\":{\"node\":{\"id\":\"IC_9\"}}}}}")

(define review-done "{\"data\":{\"addPullRequestReview\":{\"pullRequestReview\":{\"id\":\"PRR_9\"}}}}")

(define (writes-work!)
  (git-forge-test/github:route! '("mutation" "addComment(") comment-done)
  (git-forge-test/github:route! '("mutation" "addPullRequestReview(") review-done))

(define (answers!)
  (git-forge-test/github:reset!)
  (git-forge-test/github:sign-in!)
  (git-forge-test/github:answer! '("pullRequests(states: OPEN") "pulls")
  (git-forge-test/github:answer! '("issues(states: OPEN") "issues")
  (git-forge-test/github:answer! '("search(query: $search") "search")
  (git-forge-test/github:route! '("pullRequests(headRefName: $branch") (real "branch"))
  (git-forge-test/github:route! '("issueOrPullRequest") (real "topic"))
  (git-forge-test/github:answer! '("issueOrPullRequest" "\"number\":7") "issue")
  (git-forge-test/github:answer! '("timelineItems(first: 100, after: $after" "\"after\":\"TL1\"") "timeline-2")
  (git-forge-test/github:route! '("reviewThreads(first: 100, after: $after)" "\"after\":\"TH1\"") (real "threads-2"))
  (git-forge-test/github:answer! '("comments(first: 100, after: $after)" "\"after\":\"TC1\"" "\"id\":\"T_1\"") "thread-comments-2")
  (git-forge-test/github:route! '("commits(first: 100, after: $after)" "\"after\":\"CO1\"") (real "commits-2"))
  (git-forge-test/github:answer! '("contexts(first: 100, after: $after)" "\"after\":\"CH1\"" "\"number\":2") "checks-2")
  (looks! head (list head) '()))

(define (writes)
  (filter (lambda (text) (and (> (string-length text) 8) (string=? "mutation" (substring text 0 8))))
    (map (lambda (r) (cdr (assoc "text" r))) (git-forge-test/github:requests))))

(define (holds? text part) (git-status-test:contains? text part))

(define sent '())

(hooks:add! git-forge:sent
  (lambda (topic kind) (set! sent (cons (list (git-forge/model:topic-number topic) kind) sent))))

(define set-up '())

(hooks:add! git-forge:message-mode-hook (lambda () (set! set-up (cons (buffers:name (buffers:current)) set-up))))

(define (lines) (git-status-test:status))

(define (shows? text) (exists (lambda (l) (holds? l text)) (lines)))

(define (wait-for text)
  (test-runner:wait-until (lambda () (shows? text)) (lambda () (lines)))
  (git-status-test:settle!))

(define (press! keys) (git-status-test:press! keys))

(define (type! text) (test-user:type! text) (git-status-test:settle!))

(define (shown) (git-status-test:shown-buffer))

(define (text-of name)
  (let ([doc (buffers:document (buffers:find name))])
    (document:text doc 1 (- (document:length doc) 1))))

(define (draft number kind) (git-forge/drafts:load place number kind))

(define (drafts number) (git-forge/drafts:of place number))

(define (status!)
  (git-status:show repo)
  (git-status-test:settle!)
  (wait-for "Rename the"))

;; A page opened from its row, which reads it.
(define (open! title)
  (status!)
  (unless (shows? title)
    (git-status-test:go-to! "Issues (1)")
    (press! "TAB"))
  (git-status-test:go-to! title)
  (press! "RET")
  (wait-for "Conversation"))

(define (open-rename!) (open! "Rename the button"))

(define (forget-drafts!)
  (for-each (lambda (b) (buffers:kill! b))
    (filter (lambda (b) (holds? (buffers:name b) "octo/widget#")) (buffers:all)))
  (for-each
    (lambda (number)
      (for-each (lambda (d) (git-forge/drafts:delete! place number (git-forge/drafts:draft-kind d))) (drafts number)))
    '(2 7)))

(define (fresh!)
  (forget-drafts!)
  (answers!)
  (writes-work!)
  (set! sent '())
  (git-status-test:take-said!)
  (git-status-test:take-asked!))

(define (wait-sent)
  (test-runner:wait-until (lambda () (pair? sent)) (lambda () (git-status-test:take-said!)))
  (git-status-test:settle!))

(define (wait-said part)
  (let ([said '()])
    (test-runner:wait-until
      (lambda ()
        (set! said (append said (git-status-test:take-said!)))
        (find (lambda (text) (holds? text part)) said))
      (lambda () (list said (git-status-test:take-asked!) (writes))))
    (git-status-test:settle!)
    (find (lambda (text) (holds? text part)) said)))

;; A send that was not confirmed ends by saying why on its draft.
(define (wait-held number kind)
  (test-runner:wait-until
    (lambda () (let ([d (draft number kind)]) (and d (git-forge/drafts:draft-note d) #t)))
    (lambda () (list (drafts number) (map git-forge/drafts:draft-note (drafts number)) (git-status-test:take-asked!)
                     (git-status-test:take-said!) (writes))))
  (git-status-test:settle!)
  (git-forge/drafts:draft-note (draft number kind)))

(answers!)

(test "R on a page opens a message named for what it will do, in markdown's mode, and C-c C-c sends it"
  (fresh!)
  (open-rename!)
  (press! "R")
  (check-equal? "Comment octo/widget#2" (shown))
  (check (member "Comment octo/widget#2" set-up))
  (type! "Looks right.")
  (check-equal? '() (writes))
  (press! "C-c C-c")
  (wait-sent)
  (check-equal? '((2 comment)) sent)
  (check-equal? 1 (length (writes)))
  (check (holds? (car (writes)) "\"body\":\"Looks right.\""))
  (check (not (buffers:find "Comment octo/widget#2")))
  (check-equal? "*git-forge: octo/widget#2*" (shown))
  (check-equal? '() (drafts 2))
  (check (member "Commented on #2" (git-status-test:take-said!))))

(define (requested)
  (map (lambda (r) (cdr (assoc "text" r))) (git-forge-test/github:requests)))

(test "once a message is sent only its topic is fetched again"
  (fresh!)
  (open-rename!)
  (press! "R")
  (type! "Looks right.")
  (let ([before (length (requested))])
    (press! "C-c C-c")
    (wait-sent)
    (test-runner:wait-until
      (lambda () (exists (lambda (text) (holds? text "timelineItems(")) (list-tail (requested) before))))
    (check (not (exists (lambda (text) (or (holds? text "states: OPEN") (holds? text "search(query")))
                  (list-tail (requested) before))))))

(define (approved-topic)
  (replaced (real "topic") "\"latestOpinionatedReviews\":{\"nodes\":[]}"
    (string-append "\"latestOpinionatedReviews\":{\"nodes\":[{\"state\":\"APPROVED\",\"author\":{\"login\":\"grace\"},"
      "\"commit\":{\"oid\":\"" head "\"}}]}")))

(test "after an approval the page and the row show approved"
  (fresh!)
  (open-rename!)
  (git-forge-test/github:route! '("issueOrPullRequest") (approved-topic))
  (looks! head (list head) '())
  (git-status-test:answer! "y")
  (press! "N a")
  (wait-sent)
  (wait-for "grace  approved")
  (status!)
  (check (member "approved" (map test-user:element-text
                              (test-user:elements (git-status-test:drawn) "git-forge-row-state")))))

(test "C-c C-n comments on an issue too"
  (fresh!)
  (looks! head '() '() (cons "__typename" "Issue") (cons "number" 7))
  (open! "The lamp flickers")
  (press! "C-c C-n")
  (check-equal? "Comment octo/widget#7" (shown))
  (type! "Seen here as well.")
  (press! "C-c C-c")
  (wait-sent)
  (check-equal? '((7 comment)) sent)
  (check-equal? 1 (length (writes))))

(test "an empty message is not sent"
  (fresh!)
  (open-rename!)
  (press! "N r r")
  (check-equal? "Request changes octo/widget#2" (shown))
  (press! "C-c C-c")
  (check (member "An empty message is not sent" (git-status-test:take-said!)))
  (press! "C-c C-k")
  (check-equal? '() (git-status-test:take-asked!))
  (check (not (buffers:find "Request changes octo/widget#2")))
  (check-equal? '() (writes)))

(test "N r r requests changes and N r c reviews with a comment only, each naming the commit you read"
  (for-each
    (lambda (keys name kind event)
      (fresh!)
      (open-rename!)
      (press! keys)
      (check-equal? name (shown))
      (type! "Please name it.")
      (press! "C-c C-c")
      (wait-sent)
      (check-equal? (list (list 2 kind)) sent)
      (check (holds? (car (writes)) (string-append "\"event\":\"" event "\"")))
      (check (holds? (car (writes)) (string-append "\"commit\":\"" head "\""))))
    '("N r r" "N r c")
    '("Request changes octo/widget#2" "Review octo/widget#2")
    '(request-changes review)
    '("REQUEST_CHANGES" "COMMENT")))

(test "N a asks, y approves the commit you read, n sends nothing and m opens the message"
  (fresh!)
  (open-rename!)
  (git-status-test:take-asked!)
  (git-status-test:answer! "n")
  (press! "N a")
  (check-equal? '("Approve #2 Rename the button? ") (git-status-test:take-asked!))
  (check-equal? '() (writes))
  (git-status-test:answer! "m")
  (press! "N a")
  (check-equal? "Approve octo/widget#2" (shown))
  (press! "C-c C-k")
  (open-rename!)
  (git-status-test:answer! "y")
  (press! "N a")
  (wait-sent)
  (check-equal? '((2 approve)) sent)
  (check-equal? 1 (length (writes)))
  (check (holds? (car (writes)) "\"event\":\"APPROVE\""))
  (check (holds? (car (writes)) (string-append "\"commit\":\"" head "\""))))

(test "approving a pull request you have not opened says so"
  (fresh!)
  (open-rename!)
  (git-forge/drafts:close!)
  (delete-file (git-forge/drafts:path))
  (git-status-test:take-asked!)
  (git-status-test:answer! "n")
  (press! "N a")
  (check-equal? '("Approve #2 Rename the button, which you have not opened? ") (git-status-test:take-asked!)))

(define other-commit (make-string 40 #\c))

(define page-name "*git-forge: octo/widget#2*")

(define (forget-reading!)
  (git-forge/drafts:close!)
  (delete-file (git-forge/drafts:path)))

(define (reading-while-asked q options)
  (git-forge/drafts:set-read-head! place 2 other-commit)
  (git-status-test:multiple-choice-answer q options))

(test "an approval names the commit that was read when it asked, not one that arrives while the question stands"
  (fresh!)
  (open-rename!)
  (git-status-test:answer! "y")
  (options:set! ask:multiple-choice-reader reading-while-asked)
  (press! "N a")
  (options:set! ask:multiple-choice-reader git-status-test:multiple-choice-answer)
  (wait-sent)
  (check-equal? other-commit (git-forge/drafts:read-head place 2))
  (check (holds? (car (writes)) (string-append "\"commit\":\"" head "\""))))

(test "what a refresh brings to a page already left is not read"
  (fresh!)
  (open-rename!)
  ;; Another view may show the page too.
  (buffers:kill! (buffers:find page-name))
  (status!)
  (check-equal? head (git-forge/drafts:read-head place 2))
  (git-forge-test/github:route-slow! '("issueOrPullRequest" "\"number\":2")
    (replaced (real "topic") head other-commit) 1)
  (git-status-test:go-to! "Rename the button")
  ;; press! would wait for the refresh.
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (equal? page-name (shown))) (lambda () (shown)))
  (test-user:press! "q")
  (test-runner:wait-until (lambda () (null? (views:showing (buffers:find page-name)))) (lambda () (shown)))
  (test-runner:wait-until
    (lambda ()
      (let-values ([(value age) (git-forge:saved (git-forge:topic (git-forge:repository repo) 2))])
        (equal? other-commit (git-forge/model:pull-head-commit (git-forge/model:topic-pull value)))))
    (lambda () (lines)))
  (git-status-test:settle!)
  (check-equal? head (git-forge/drafts:read-head place 2)))

(test "an approval's message opened again keeps the commit it was begun against"
  (fresh!)
  (open-rename!)
  (status!)
  (forget-reading!)
  (git-status-test:go-to! "Rename the button")
  (git-status-test:answer! "m")
  (press! "N a")
  (type! "Read on the web.")
  (let ([begun (git-forge/drafts:draft-head (draft 2 'approve))])
    (check (string? begun))
    (buffers:kill! (buffers:find "Approve octo/widget#2"))
    (git-forge-test/github:route! '("pullRequests(states: OPEN") (replaced (answer-file "pulls") begun other-commit))
    (git-forge:refresh (git-forge:pulls (git-forge:repository repo)))
    (status!)
    (git-status-test:go-to! "Rename the button")
    (press! "N a")
    (check-equal? "Approve octo/widget#2" (shown))
    (check-equal? "Read on the web." (text-of "Approve octo/widget#2"))
    (check-equal? begun (git-forge/drafts:draft-head (draft 2 'approve)))))

(test "after new commits an approval says how many and sends nothing until you say, and then names the commit you read"
  (fresh!)
  (open-rename!)
  (let ([new (git-forge-test/repositories:commit! folder "button" "one\ntwo\n")])
    (git folder "push" "-q" "origin" "HEAD:refs/pull/2/head" "HEAD:refs/heads/fix-2")
    (looks! new (list head new) '())
    (git-status-test:take-asked!)
    (git-status-test:answer! "y" "s")
    (press! "N a")
    (check-equal? "1 commit since you read it; nothing was sent" (wait-said "nothing was sent"))
    (check-equal? '("Approve #2 Rename the button? " "1 commit since you read it: ") (git-status-test:take-asked!))
    (check-equal? '() (writes))
    ;; An approval with no text leaves no draft, so the same act asks again.
    (check-equal? '() (drafts 2))
    (git-status-test:answer! "y" "a")
    (press! "N a")
    (wait-sent)
    (check (holds? (car (writes)) (string-append "\"commit\":\"" head "\"")))
    (git folder "reset" "-q" "--hard" head)
    (git folder "push" "-q" "-f" "origin" "HEAD:refs/pull/2/head" "HEAD:refs/heads/fix-2")))

(test "after new commits the diff of them can be seen before approving"
  (fresh!)
  (open-rename!)
  (let ([new (git-forge-test/repositories:commit! folder "button" "one\nsix\n")])
    (git folder "push" "-q" "origin" "HEAD:refs/pull/2/head" "HEAD:refs/heads/fix-2")
    (looks! new (list head new) '())
    (git-status-test:answer! "y" "d")
    (press! "N a")
    (wait-said "N d shows the whole diff")
    (check-equal? "*git-diff: clone #2 since you read it*" (shown))
    (check (shows? "+six"))
    (check-equal? '() (writes))
    (git folder "reset" "-q" "--hard" head)
    (git folder "push" "-q" "-f" "origin" "HEAD:refs/pull/2/head" "HEAD:refs/heads/fix-2")))

(test "after a force push it says that the branch was rewritten"
  (fresh!)
  (open-rename!)
  (looks! (make-string 40 #\e) (list (make-string 40 #\e)) '())
  (git-status-test:take-asked!)
  (git-status-test:answer! "y" "s")
  (press! "N a")
  (check-equal? "The branch was rewritten since you read it; nothing was sent" (wait-said "rewritten"))
  (check-equal? '() (writes)))

(test "R with a region starts the message with it quoted, and a second quote is added to the text"
  (fresh!)
  (open-rename!)
  (git-status-test:go-to! "Please name it.")
  (press! "C-SPC")
  (press! "C-e")
  (press! "R")
  (check-equal? "> Please name it.\n\n" (text-of "Comment octo/widget#2"))
  (type! "Done.")
  (open-rename!)
  (git-status-test:go-to! "First.")
  (press! "C-u R")
  (check-equal? "> Please name it.\n\nDone.\n\n> First.\n\n" (text-of "Comment octo/widget#2")))

(test "the text is there again after the buffer is closed and after the drafts file is closed, and the page names it"
  (fresh!)
  (open-rename!)
  (press! "R")
  (type! "Half a thought")
  (buffers:kill! (buffers:find "Comment octo/widget#2"))
  (git-forge/drafts:close!)
  (open-rename!)
  (check (shows? "Your comment is not sent: Half a thought  Open"))
  (press! "R")
  (check-equal? "Half a thought" (text-of "Comment octo/widget#2"))
  (check-equal? '() (writes)))

(test "the text is saved shortly after typing stops"
  (fresh!)
  (open-rename!)
  (press! "R")
  (type! "Still typing")
  (test-runner:wait-until
    (lambda () (equal? "Still typing" (git-forge/drafts:draft-body (draft 2 'comment))))))

(test "C-c C-k asks when there is text, and keeps it on no"
  (fresh!)
  (open-rename!)
  (press! "R")
  (type! "Never mind")
  (git-status-test:take-asked!)
  (git-status-test:answer! #f)
  (press! "C-c C-k")
  (check-equal? '("Throw away this comment? ") (git-status-test:take-asked!))
  (check-equal? "Comment octo/widget#2" (shown))
  (git-status-test:answer! #t)
  (press! "C-c C-k")
  (check (not (buffers:find "Comment octo/widget#2")))
  (check-equal? '() (drafts 2)))

(test "a refusal stands over the text, which is kept"
  (fresh!)
  (git-forge-test/github:route! '("mutation" "addComment(")
    "{\"data\":{\"addComment\":null},\"errors\":[{\"type\":\"FORBIDDEN\",\"message\":\"Not allowed here\"}]}")
  (open-rename!)
  (press! "R")
  (type! "A comment")
  (press! "C-c C-c")
  (check-equal? "github.example: Not allowed here" (wait-held 2 'comment))
  (check-equal? "Comment octo/widget#2" (shown))
  (check-equal? "A comment" (text-of "Comment octo/widget#2"))
  (check-equal? "A comment" (git-forge/drafts:draft-body (draft 2 'comment))))

(define (send-comment! text)
  (open-rename!)
  (press! "R")
  (type! text)
  (press! "C-c C-c"))

(test "after no answer Tuna looks, and what arrived is not sent again"
  (fresh!)
  (git-forge-test/github:route! '("mutation" "addComment(") "gone" 502 '())
  (looks! head (list head) (list (posted "IC_2" "A comment\r\n" "2030-03-03T10:00:00Z")))
  (git-forge-test/github:route-once! '("query Look(") (look-answer head (list head) '()))
  (send-comment! "A comment")
  (wait-sent)
  (check-equal? 1 (length (writes)))
  (check-equal? '() (drafts 2))
  (check (not (buffers:find "Comment octo/widget#2"))))

(test "after no answer what did not arrive is kept, and C-c C-c sends it again"
  (fresh!)
  (git-forge-test/github:route! '("mutation" "addComment(") "gone" 502 '())
  (send-comment! "A comment")
  (check-equal? "GitHub does not have it. C-c C-c sends it again." (wait-held 2 'comment))
  (writes-work!)
  (press! "C-c C-c")
  (wait-sent)
  (check-equal? 2 (length (writes))))

(test "when Tuna cannot look it says the message may have arrived, and looks before the next send"
  (fresh!)
  (git-forge-test/github:route! '("mutation" "addComment(") "gone" 502 '())
  (git-forge-test/github:route! '("query Look(") "no" 500 '())
  (git-forge-test/github:route-once! '("query Look(") (look-answer head (list head) '()))
  (send-comment! "A comment")
  (check (holds? (wait-held 2 'comment) "It may have arrived"))
  (buffers:kill! (buffers:find "Comment octo/widget#2"))
  (git-forge/drafts:close!)
  ;; The next opening finds it.
  (looks! head (list head) (list (posted "IC_2" "A comment" "2030-03-03T10:00:00Z")))
  (open-rename!)
  (press! "R")
  (wait-sent)
  (check-equal? 1 (length (writes)))
  (check-equal? '() (drafts 2)))

(test "while a message is sent its text cannot be edited, and a second C-c C-c does nothing"
  (fresh!)
  (git-forge-test/github:route-slow! '("mutation" "addComment(") comment-done 2)
  (open-rename!)
  (press! "R")
  (type! "Once")
  (test-user:press! "C-c C-c")
  (test-runner:wait-until (lambda () (pair? (writes))))
  (check (buffers:read-only? (buffers:find "Comment octo/widget#2")))
  (test-user:press! "C-c C-c")
  (wait-sent)
  (check-equal? 1 (length (writes))))

(test "opening, reading and refreshing write nothing"
  (fresh!)
  (open-rename!)
  (press! "g")
  (press! "N d")
  (open-rename!)
  (press! "N l")
  (wait-for "Assigned to me")
  (check-equal? '() (writes)))

(test "on your own pull request approving and requesting changes are refused with the reason, before you write"
  (fresh!)
  (git-forge-test/github:route! '("issueOrPullRequest")
    (replaced (real "topic") "\"title\":\"Rename the button\"" "\"title\":\"Rename the button\",\"viewerDidAuthor\":true"))
  (open-rename!)
  (press! "g")
  (wait-for "does not allow it on your own pull request")
  (check (shows? "Approve and request changes: GitHub does not allow it on your own pull request"))
  (git-status-test:take-said!)
  (press! "N a")
  (check (member "GitHub does not allow it on your own pull request" (git-status-test:take-said!)))
  (check (not (buffers:find "Approve octo/widget#2")))
  (check-equal? '() (writes)))

(test "a merged pull request says so"
  (fresh!)
  (git-forge-test/github:route! '("issueOrPullRequest") (replaced (real "topic") "\"state\":\"OPEN\"" "\"state\":\"MERGED\""))
  (open-rename!)
  (press! "g")
  (wait-for "it is merged")
  (check-equal? '() (writes)))

(test "a locked conversation and an archived repository take no message, and each says which"
  (for-each
    (lambda (old new reason)
      (fresh!)
      (git-forge-test/github:route! '("issueOrPullRequest") (replaced (real "topic") old new))
      (open-rename!)
      (press! "g")
      (wait-for reason)
      (check (exists (lambda (report) (holds? (cadr report) (string-append "Cannot comment: " reason)))
               (git-status-test:press-reporting! "R")))
      (check (not (buffers:find "Comment octo/widget#2")))
      (check-equal? '() (writes)))
    '("\"title\":\"Rename the button\"" "\"nameWithOwner\":\"octo/widget\",")
    '("\"title\":\"Rename the button\",\"locked\":true" "\"nameWithOwner\":\"octo/widget\",\"isArchived\":true,")
    '("the conversation is locked" "the repository is archived")))

(test "the page's Reviews lists each reviewer's latest verdict, whether on an older commit, and who is still asked"
  (fresh!)
  (git-forge-test/github:route! '("issueOrPullRequest")
    (replaced
      (replaced (real "topic") "\"latestOpinionatedReviews\":{\"nodes\":[]}"
        (string-append "\"latestOpinionatedReviews\":{\"nodes\":[{\"state\":\"APPROVED\",\"author\":{\"login\":\"grace\"},"
          "\"commit\":{\"oid\":\"" (make-string 40 #\c) "\"}}]}"))
      "\"reviewRequests\":{\"nodes\":[]}"
      "\"reviewRequests\":{\"nodes\":[{\"requestedReviewer\":{\"login\":\"linus\"}}]}"))
  (open-rename!)
  (press! "g")
  (wait-for "Reviews")
  (check (shows? "grace  approved  on an older commit"))
  (check (shows? "linus  requested")))

(test "the buttons of the page answer as the keys do"
  (fresh!)
  (open-rename!)
  (let ([button (find (lambda (e) (equal? "Comment" (test-user:element-text e)))
                  (test-user:elements (git-status-test:drawn) "ui-button"))])
    (test-user:click-element! button)
    (git-status-test:settle!)
    (check-equal? "Comment octo/widget#2" (shown))))

(define (with-drafts-file proc)
  (forget-drafts!)
  (git-forge/drafts:close!)
  (when (file-exists? (git-forge/drafts:path)) (delete-file (git-forge/drafts:path)))
  (proc))

(define (in-file proc)
  (let ([db (sqlite-open (git-forge/drafts:path) (sqlite-open-options read-write create))])
    (dynamic-wind void (lambda () (proc db)) (lambda () (sqlite-close db)))))

(define (kept-comment body)
  (git-forge/drafts:make-draft place 2 'comment body #f #f #f))

(test "a drafts file of an earlier form is brought up to date and keeps its drafts"
  (with-drafts-file
    (lambda ()
      (in-file (lambda (db)
                 (sqlite-execute db
                   "create table draft (forge text not null, host text not null, owner text not null,
                      repository text not null, number integer not null, kind text not null, body text not null,
                      attempt text, note text, head text, primary key (host, owner, repository, number, kind)) strict")
                 (sqlite-execute db
                   "insert into draft values ('github', 'github.example', 'octo', 'widget', 2, 'comment', 'Old words', null, null, null)")
                 (sqlite-execute db "pragma user_version = 1")))
      (check-equal? "Old words" (git-forge/drafts:draft-body (draft 2 'comment)))
      (git-forge/drafts:set-read-head! place 2 head)
      (check-equal? head (git-forge/drafts:read-head place 2)))))

(test "a damaged drafts file is moved aside under a name that says so, and the message names it"
  (with-drafts-file
    (lambda ()
      (call-with-port (open-file-output-port (git-forge/drafts:path) (file-options no-fail))
        (lambda (out) (put-bytevector out (make-bytevector 8192 7))))
      (let ([reports (git-status-test:reports-during (lambda () (git-forge/drafts:save! (kept-comment "New words"))))])
        (check (exists (lambda (r) (holds? (cadr r) "drafts-damaged-")) reports)))
      (check-equal? "New words" (git-forge/drafts:draft-body (draft 2 'comment)))
      (check (exists (lambda (name) (holds? name "drafts-damaged-"))
               (directory-list (path-parent (git-forge/drafts:path))))))))

(define (damaged-files)
  (filter (lambda (name) (holds? name "drafts-damaged-")) (directory-list (path-parent (git-forge/drafts:path)))))

(define damaged '())

(commands:define-command (kill-current) "Kills the current buffer." (buffers:kill! (buffers:current)))

(keys:bind! keys:global "C-c z" kill-current)

(define asked '())

(define answer #f)

(options:set! ask:yes-or-no-reader (lambda (question) (set! asked (cons question asked)) answer))

(test "a drafts file from a later version is left alone, and the buffer says the text is not saved"
  (with-drafts-file
    (lambda ()
      (answers!)
      (open-rename!)
      (git-forge/drafts:close!)
      (when (file-exists? (git-forge/drafts:path)) (delete-file (git-forge/drafts:path)))
      (in-file (lambda (db) (sqlite-execute db "pragma user_version = 9")))
      (set! damaged (damaged-files))
      (press! "R")
      (type! "Words to keep")
      (let ([line (test-user:element-text
                    (car (test-user:elements (test-user:screen) "git-forge-message-state")))])
        (check (holds? line "Not saved: "))
        (check (holds? line "written by a later Tuna")))
      (check-equal? "Words to keep" (text-of "Comment octo/widget#2"))
      (check-equal? 9 (in-file (lambda (db) (sqlite-value db "pragma user_version"))))
      (check-equal? damaged (damaged-files))
      (set! asked '())
      (test-user:press! "C-c z")
      (test-runner:wait-until (lambda () (pair? asked)) (lambda () asked))
      (git-status-test:settle!)
      (check (buffers:find "Comment octo/widget#2"))
      (check (exists (lambda (entry) (entry 'exit)) (hooks:entries ending:questions)))
      (set! answer #t)
      (press! "C-c z")
      (check (not (buffers:find "Comment octo/widget#2"))))))
