#!tuna
(plugin (git-forge github))
(import (git-forge failure) (git-forge model) (git-forge backend) (git-forge auth) (git-forge graphql)
        (forges) (tables))

(define %labels "labels(first: 10) { nodes { name color } } assignees(first: 10) { nodes { login } }")

(define %reviewer "requestedReviewer { ... on User { login } ... on Team { slug } ... on Bot { login } }")

(define %pull-row
  (string-append
    "fragment PullRow on PullRequest {
       __typename number title url state isDraft createdAt updatedAt author { login } viewerDidAuthor locked
       repository { nameWithOwner isArchived viewerPermission defaultBranchRef { name } }
       baseRefName baseRefOid headRefName headRefOid headRepository { nameWithOwner } maintainerCanModify
       reviewDecision mergeable additions deletions changedFiles totalCommentsCount "
    %labels
    " reviewRequests(first: 10) { nodes { " %reviewer " } }
       latestOpinionatedReviews(first: 10) { nodes { state author { login } body submittedAt commit { oid } } }
       rollup: commits(last: 1) { nodes { commit { statusCheckRollup { state contexts {
         checkRunCountsByState { state count } statusContextCountsByState { state count } } } } } }
     }"))

;; A pull request's state and an issue's are two types, which one response
;; name cannot hold.
(define %issue-row
  (string-append
    "fragment IssueRow on Issue {
       __typename number title url issueState: state createdAt updatedAt author { login } viewerDidAuthor locked
       repository { nameWithOwner isArchived viewerPermission } comments { totalCount } "
    %labels " }"))

(define (%page selection) (string-append "{ totalCount pageInfo { hasNextPage endCursor } nodes { " selection " } }"))

(define %pulls-query
  (string-append
    "query($owner: String!, $name: String!, $after: String) { repository(owner: $owner, name: $name) {
       list: pullRequests(states: OPEN, first: 25, after: $after, orderBy: {field: UPDATED_AT, direction: DESC}) "
    (%page "...PullRow") " } } " %pull-row))

(define %issues-query
  (string-append
    "query($owner: String!, $name: String!, $after: String) { repository(owner: $owner, name: $name) {
       list: issues(states: OPEN, first: 25, after: $after, orderBy: {field: UPDATED_AT, direction: DESC}) "
    (%page "...IssueRow") " } } " %issue-row))

(define %branch-query
  (string-append
    "query($owner: String!, $name: String!, $branch: String!, $after: String) { repository(owner: $owner, name: $name) {
       list: pullRequests(headRefName: $branch, first: 25, after: $after, orderBy: {field: CREATED_AT, direction: DESC}) "
    (%page "...PullRow") " } } " %pull-row))

(define %search-query
  (string-append
    "query($search: String!, $after: String) {
       list: search(query: $search, type: ISSUE, first: 25, after: $after) {
         totalCount: issueCount pageInfo { hasNextPage endCursor } nodes { ...PullRow ...IssueRow } } } "
    %pull-row " " %issue-row))

(define %common-types
  "ISSUE_COMMENT, LABELED_EVENT, UNLABELED_EVENT, ASSIGNED_EVENT, UNASSIGNED_EVENT, RENAMED_TITLE_EVENT, CLOSED_EVENT, REOPENED_EVENT, CROSS_REFERENCED_EVENT")

(define %pull-types
  (string-append %common-types
    ", PULL_REQUEST_REVIEW, PULL_REQUEST_COMMIT, HEAD_REF_FORCE_PUSHED_EVENT, REVIEW_REQUESTED_EVENT, MERGED_EVENT, READY_FOR_REVIEW_EVENT, CONVERT_TO_DRAFT_EVENT"))

(define %assignee "assignee { ... on User { login } ... on Bot { login } ... on Mannequin { login } ... on Organization { login } }")

(define %common-events
  (string-append
    "__typename
     ... on IssueComment { author { login } createdAt body }
     ... on LabeledEvent { createdAt actor { login } label { name } }
     ... on UnlabeledEvent { createdAt actor { login } label { name } }
     ... on AssignedEvent { createdAt actor { login } " %assignee " }
     ... on UnassignedEvent { createdAt actor { login } " %assignee " }
     ... on RenamedTitleEvent { createdAt actor { login } previousTitle currentTitle }
     ... on ClosedEvent { createdAt actor { login } }
     ... on ReopenedEvent { createdAt actor { login } }
     ... on CrossReferencedEvent { createdAt actor { login } source { ... on PullRequest { number title } ... on Issue { number title } } }"))

(define %pull-events
  (string-append
    %common-events
    " ... on PullRequestReview { author { login } state body submittedAt commit { oid } }
     ... on PullRequestCommit { commit { oid messageHeadline committedDate author { name user { login } } } }
     ... on HeadRefForcePushedEvent { createdAt actor { login } beforeCommit { oid } afterCommit { oid } }
     ... on ReviewRequestedEvent { createdAt actor { login } " %reviewer " }
     ... on MergedEvent { createdAt actor { login } commit { oid } }
     ... on ReadyForReviewEvent { createdAt actor { login } }
     ... on ConvertToDraftEvent { createdAt actor { login } }"))

(define %thread-comment "author { login } body createdAt outdated commit { oid }")

(define %thread
  (string-append "id isResolved isOutdated subjectType path line startLine originalLine diffSide comments(first: 100) "
                 (%page %thread-comment)))

(define %commit "commit { oid messageHeadline committedDate }")

(define %check
  "__typename
   ... on CheckRun { name status conclusion detailsUrl description: title isRequired(pullRequestNumber: $number) checkSuite { workflowRun { workflow { name } } } }
   ... on StatusContext { context state targetUrl description isRequired(pullRequestNumber: $number) }")

(define %latest-review "state author { login } body submittedAt commit { oid }")

(define (%timeline types events)
  (string-append "timelineItems(first: 100, itemTypes: [" types "]) " (%page events)))

(define %topic-query
  (string-append
    "query($owner: String!, $name: String!, $number: Int!) { repository(owner: $owner, name: $name) {
       topic: issueOrPullRequest(number: $number) {
         ... on PullRequest { id body ...PullRow "
    (%timeline %pull-types %pull-events)
    " reviewThreads(first: 100) " (%page %thread)
    " latestReviews(first: 50) { nodes { " %latest-review " } }"
    " commits(first: 100) " (%page %commit)
    " head: commits(last: 1) { nodes { commit { statusCheckRollup { id contexts(first: 100) " (%page %check) " } } } } }
         ... on Issue { id body ...IssueRow "
    (%timeline %common-types %common-events)
    " } } } } " %pull-row " " %issue-row))

(define (%node-query type connection selection extra)
  (string-append "query($id: ID!, $after: String" extra ") { node(id: $id) { ... on " type " { page: " connection " "
                 (%page selection) " } } }"))

(define (%ref object . keys)
  (let loop ([object object] [keys keys])
    (cond
      [(null? keys) (if (eq? object 'null) #f object)]
      [(pair? object)
       (let ([entry (assoc (car keys) object)])
         (and entry (loop (cdr entry) (cdr keys))))]
      [else #f])))

(define (%put object key value)
  (map (lambda (entry) (if (string=? (car entry) key) (cons key value) entry)) object))

(define (%nodes connection) (vector->list (or (%ref connection "nodes") '#())))

(define (%whole connection send query variables)
  (if (not (%ref connection "pageInfo" "hasNextPage"))
      connection
      (let loop ([after (%ref connection "pageInfo" "endCursor")] [pages (list (%nodes connection))])
        (let ([page (%ref (send query (cons (cons "after" after) variables)) "node" "page")])
          (unless page
            (git-forge/failure:fail 'server "The answer lost a page part way"))
          (let ([pages (cons (%nodes page) pages)])
            (if (%ref page "pageInfo" "hasNextPage")
                (loop (%ref page "pageInfo" "endCursor") pages)
                (%put connection "nodes" (list->vector (apply append (reverse pages))))))))))

(define (%update object key change)
  (if (%ref object key) (%put object key (change (%ref object key))) object))

(define (%whole-topic topic number send)
  (let* ([id (%ref topic "id")]
         [type (%ref topic "__typename")]
         [node (list (cons "id" id))]
         [pull? (equal? type "PullRequest")]
         [topic (%update topic "timelineItems"
                  (lambda (c)
                    (%whole c send
                      (%node-query type (string-append "timelineItems(first: 100, after: $after, itemTypes: ["
                                                       (if pull? %pull-types %common-types) "])")
                                   (if pull? %pull-events %common-events) "")
                      node)))])
    (if (not pull?)
        topic
        (let* ([topic (%update topic "reviewThreads"
                        (lambda (c)
                          (let ([c (%whole c send
                                     (%node-query type "reviewThreads(first: 100, after: $after)" %thread "")
                                     node)])
                            (%put c "nodes"
                              (vector-map
                                (lambda (thread)
                                  (%update thread "comments"
                                    (lambda (comments)
                                      (%whole comments send
                                        (%node-query "PullRequestReviewThread" "comments(first: 100, after: $after)" %thread-comment "")
                                        (list (cons "id" (%ref thread "id")))))))
                                (list->vector (%nodes c)))))))]
               [topic (%update topic "commits"
                        (lambda (c)
                          (%whole c send (%node-query type "commits(first: 100, after: $after)" %commit "") node)))]
               [rollup (let ([heads (%nodes (%ref topic "head"))])
                         (and (pair? heads) (%ref (car heads) "commit" "statusCheckRollup")))])
          (if rollup
              (cons (cons "checks"
                          (%whole (%ref rollup "contexts") send
                            (%node-query "StatusCheckRollup" "contexts(first: 100, after: $after)" %check ", $number: Int!")
                            (list (cons "id" (%ref rollup "id")) (cons "number" number))))
                    topic)
              topic)))))

(define (%fetch token address host datum cursor)
  (let ([client (git-forge/graphql:make-client)]
        [partial? #f])
    (define (send query variables)
      (let-values ([(data some?) (git-forge/graphql:query client address token host query variables)])
        (when some? (set! partial? #t))
        data))
    (define (list-document query variables . path)
      (let* ([data (send query (cons (cons "after" (or cursor 'null)) variables))]
             [connection (apply %ref data path)])
        (unless connection
          (git-forge/failure:fail 'not-found (string-append host " has no such repository, or you may not see it")))
        (list (cons "nodes" (%ref connection "nodes"))
              (cons "total" (%ref connection "totalCount"))
              (cons "more" (and (%ref connection "pageInfo" "hasNextPage") #t))
              (cons "cursor" (or (%ref connection "pageInfo" "endCursor") 'null))
              (cons "partial" partial?))))
    (define (repository owner name) (list (cons "owner" owner) (cons "name" name)))
    (dynamic-wind
      void
      (lambda ()
        (case (car datum)
          [(pulls) (list-document %pulls-query (repository (cadr datum) (caddr datum)) "repository" "list")]
          [(issues) (list-document %issues-query (repository (cadr datum) (caddr datum)) "repository" "list")]
          [(branch) (list-document %branch-query
                                   (cons (cons "branch" (cadddr datum)) (repository (cadr datum) (caddr datum)))
                                   "repository" "list")]
          [(search) (list-document %search-query (list (cons "search" (cadr datum))) "list")]
          [(topic)
           (let* ([number (cadddr datum)]
                  [data (send %topic-query (cons (cons "number" number) (repository (cadr datum) (caddr datum))))]
                  [topic (%ref data "repository" "topic")])
             (unless topic
               (git-forge/failure:fail 'not-found
                 (string-append host " has no #" (number->string number) " in " (cadr datum) "/" (caddr datum))))
             (let ([topic (%whole-topic topic number send)])
               (list (cons "topic" topic) (cons "partial" partial?))))]
          [else (git-forge/failure:fail 'unsupported "GitHub cannot read that")]))
      (lambda () (git-forge/graphql:close-client! client)))))

(define (%posted-fields reviews?)
  (string-append "id createdAt body viewerDidAuthor" (if reviews? " state commit { oid }" "")))

(define (%backwards selection)
  (string-append "{ pageInfo { hasPreviousPage startCursor } nodes { " selection " } }"))

;; A comment's time is the forge's, so what was there at one look and what
;; came after are told apart without this computer's clock.
(define (%look-query reviews?)
  (let ([posted (string-append "posted: " (if reviews? "reviews" "comments") "(last: 100) "
                  (%backwards (%posted-fields reviews?)))])
    (string-append
      "query Look($owner: String!, $name: String!, $number: Int!) { repository(owner: $owner, name: $name) {
         topic: issueOrPullRequest(number: $number) {
           ... on PullRequest { id ...PullRow " posted
      " after: commits(last: 100) " (%backwards "commit { oid }") " }
           ... on Issue { id ...IssueRow posted: comments(last: 100) " (%backwards (%posted-fields #f)) " } } } } "
      %pull-row " " %issue-row)))

(define (%older-query type connection selection)
  (string-append "query LookOlder($id: ID!, $before: String) { node(id: $id) { ... on " type " { page: " connection
                 "(last: 100, before: $before) " (%backwards selection) " } } }"))

;; Calls (ENOUGH? NODES) with the nodes so far, newest first, and reads an
;; older page until it says so or there is none.
(define (%back connection send query id enough?)
  (let loop ([connection connection] [nodes (reverse (%nodes connection))])
    (if (or (enough? nodes) (not (%ref connection "pageInfo" "hasPreviousPage")))
        nodes
        (let ([page (%ref (send query (list (cons "id" id) (cons "before" (%ref connection "pageInfo" "startCursor"))))
                      "node" "page")])
          (unless page
            (git-forge/failure:fail 'server "The answer lost a page part way"))
          (loop page (append nodes (reverse (%nodes page))))))))

(define (%posted node)
  (git-forge/model:make-posted (%ref node "id") (%ref node "createdAt") (or (%ref node "body") "")
    (%word %review-states (%ref node "state")) (%ref node "commit" "oid") (and (%ref node "viewerDidAuthor") #t)))

(define (%standing host node send reviews? read since)
  (let* ([id (%ref node "id")]
         [pull? (equal? (%ref node "__typename") "PullRequest")]
         [type (if pull? "PullRequest" "Issue")]
         [reviews? (and pull? reviews?)]
         [posted (%back (%ref node "posted") send
                   (%older-query type (if reviews? "reviews" "comments") (%posted-fields reviews?)) id
                   (lambda (nodes)
                     (or (not since)
                         (exists (lambda (n) (string<? (%ref n "createdAt") since)) nodes))))]
         [head (and pull? (%ref node "headRefOid"))]
         [since-read
           (and read head
                (if (string=? read head)
                    0
                    (let* ([is-read? (lambda (n) (string=? read (%ref n "commit" "oid")))]
                           [commits (%back (%ref node "after") send
                                      (%older-query type "commits" "commit { oid }") id
                                      (lambda (nodes) (exists is-read? nodes)))])
                      (let count ([rest commits] [n 0])
                        (cond
                          [(null? rest) #f]
                          [(is-read? (car rest)) n]
                          [else (count (cdr rest) (fx+ n 1))])))))])
    (git-forge/model:make-standing id (%topic host node) head since-read (map %posted posted))))

(define (%look token address host datum reviews? read since)
  (let ([client (git-forge/graphql:make-client)])
    (define (send query variables)
      (let-values ([(data some?) (git-forge/graphql:query client address token host query variables)])
        data))
    (dynamic-wind
      void
      (lambda ()
        (let* ([owner (cadr datum)] [name (caddr datum)] [number (cadddr datum)]
               [node (%ref (send (%look-query reviews?)
                             (list (cons "owner" owner) (cons "name" name) (cons "number" number)))
                       "repository" "topic")])
          (unless node
            (git-forge/failure:fail 'not-found
              (string-append host " has no #" (number->string number) " in " owner "/" name)))
          (%standing (git-forge/model:make-host (forges:kind github) host) node send reviews? read since)))
      (lambda () (git-forge/graphql:close-client! client)))))

(define %add-comment
  "mutation($subject: ID!, $body: String!) { addComment(input: {subjectId: $subject, body: $body}) { commentEdge { node { id } } } }")

(define %add-review
  "mutation($pull: ID!, $commit: GitObjectID, $event: PullRequestReviewEvent!, $body: String!) { addPullRequestReview(input: {pullRequestId: $pull, commitOID: $commit, event: $event, body: $body}) { pullRequestReview { id } } }")

(define %events '((approve . "APPROVE") (request-changes . "REQUEST_CHANGES") (review . "COMMENT")))

(define (%send token address host standing kind body commit)
  (if (eq? kind 'comment)
      (git-forge/graphql:mutate address token host %add-comment
        (list (cons "subject" (git-forge/model:standing-subject standing)) (cons "body" body))
        "addComment")
      (git-forge/graphql:mutate address token host %add-review
        (list (cons "pull" (git-forge/model:standing-subject standing)) (cons "commit" (or commit 'null))
              (cons "event" (cdr (assq kind %events))) (cons "body" body))
        "addPullRequestReview")))

(define (%days year month day)
  (let* ([y (if (<= month 2) (- year 1) year)]
         [era (div y 400)]
         [yoe (- y (* era 400))]
         [doy (+ (div (+ (* 153 (mod (+ month 9) 12)) 2) 5) (- day 1))]
         [doe (+ (* yoe 365) (div yoe 4) (- (div yoe 100)) doy)])
    (+ (* era 146097) doe -719468)))

;; GitHub writes every time as 2024-05-01T10:20:30Z.
(define (%time text)
  (and text
       (let ([n (lambda (from to) (string->number (substring text from to) 10))])
         (+ (* 86400 (%days (n 0 4) (n 5 7) (n 8 10))) (* 3600 (n 11 13)) (* 60 (n 14 16)) (n 17 19)))))

(define (%word words text)
  (and text
       (cond
         [(assoc text words) => cdr]
         [else text])))

(define %states '(("OPEN" . open) ("CLOSED" . closed) ("MERGED" . merged)))
(define %decisions '(("APPROVED" . approved) ("CHANGES_REQUESTED" . changes-requested) ("REVIEW_REQUIRED" . review-required)))
(define %mergeable '(("MERGEABLE" . mergeable) ("CONFLICTING" . conflicting) ("UNKNOWN" . #f)))
(define %check-states
  '(("SUCCESS" . passed) ("FAILURE" . failed) ("ERROR" . failed) ("PENDING" . pending) ("EXPECTED" . pending)
    ("TIMED_OUT" . failed) ("STARTUP_FAILURE" . failed) ("ACTION_REQUIRED" . failed) ("CANCELLED" . cancelled)
    ("SKIPPED" . skipped) ("NEUTRAL" . neutral)))
(define %review-states
  '(("APPROVED" . approved) ("CHANGES_REQUESTED" . changes-requested) ("COMMENTED" . commented)
    ("DISMISSED" . dismissed) ("PENDING" . pending)))

;; A deleted account's author is null, which GitHub shows as ghost.
(define (%login object . path)
  (let ([actor (apply %ref object path)])
    (cond
      [(not actor) "ghost"]
      [else (or (%ref actor "login") (%ref actor "slug") "ghost")])))

;; GitHub answers null for a team the token may not see.
(define (%requested node)
  (if (%ref node "requestedReviewer") (%login node "requestedReviewer") "a team"))

(define (%review node)
  (git-forge/model:make-review (%login node "author") (%word %review-states (%ref node "state"))
    (or (%ref node "body") "") (%time (%ref node "submittedAt")) (%ref node "commit" "oid")))

(define (%commit-of node)
  (git-forge/model:make-commit (%ref node "oid") (%ref node "messageHeadline") (%time (%ref node "committedDate"))))

(define %event-kinds
  '(("IssueComment" . comment) ("PullRequestReview" . review) ("PullRequestCommit" . commit)
    ("HeadRefForcePushedEvent" . force-push) ("ReviewRequestedEvent" . review-requested) ("LabeledEvent" . labeled)
    ("UnlabeledEvent" . unlabeled) ("AssignedEvent" . assigned) ("UnassignedEvent" . unassigned)
    ("RenamedTitleEvent" . renamed) ("MergedEvent" . merged) ("ClosedEvent" . closed) ("ReopenedEvent" . reopened)
    ("ReadyForReviewEvent" . ready-for-review) ("ConvertToDraftEvent" . converted-to-draft)
    ("CrossReferencedEvent" . cross-referenced)))

(define (%event node)
  (let ([kind (%word %event-kinds (%ref node "__typename"))])
    (define (event actor time body detail) (git-forge/model:make-event kind actor time body detail))
    (define (plain detail) (event (%login node "actor") (%time (%ref node "createdAt")) "" detail))
    (case kind
      [(comment) (event (%login node "author") (%time (%ref node "createdAt")) (or (%ref node "body") "") #f)]
      [(review) (let ([r (%review node)])
                  (event (git-forge/model:review-author r) (git-forge/model:review-time r) (git-forge/model:review-body r) r))]
      [(commit) (let ([c (%ref node "commit")])
                  (event (or (%ref c "author" "user" "login") (%ref c "author" "name") "ghost")
                         (%time (%ref c "committedDate")) "" (%commit-of c)))]
      [(force-push) (plain (cons (%ref node "beforeCommit" "oid") (%ref node "afterCommit" "oid")))]
      [(review-requested) (plain (%requested node))]
      [(labeled unlabeled) (plain (%ref node "label" "name"))]
      [(assigned unassigned) (plain (%login node "assignee"))]
      [(renamed) (plain (cons (%ref node "previousTitle") (%ref node "currentTitle")))]
      [(merged) (plain (%ref node "commit" "oid"))]
      [(cross-referenced) (plain (cons (%ref node "source" "number") (%ref node "source" "title")))]
      [else (plain #f)])))

(define (%thread-of node)
  (git-forge/model:make-thread (%ref node "id")
    (%word '(("LINE" . line) ("FILE" . file)) (%ref node "subjectType"))
    (%ref node "path") (%ref node "line") (%ref node "startLine") (%ref node "originalLine")
    (%word '(("LEFT" . old) ("RIGHT" . new)) (%ref node "diffSide"))
    (and (%ref node "isResolved") #t) (and (%ref node "isOutdated") #t)
    (map (lambda (c)
           (git-forge/model:make-comment (%login c "author") (or (%ref c "body") "") (%time (%ref c "createdAt"))
             (%ref c "commit" "oid") (and (%ref c "outdated") #t)))
         (%nodes (%ref node "comments")))))

(define (%check-of node)
  (if (equal? (%ref node "__typename") "StatusContext")
      (git-forge/model:make-check (%ref node "context") (%word %check-states (%ref node "state")) (%ref node "targetUrl")
        (and (%ref node "isRequired") #t) #f (%ref node "description"))
      (git-forge/model:make-check (%ref node "name")
        (if (equal? (%ref node "status") "COMPLETED") (%word %check-states (%ref node "conclusion")) 'pending)
        (%ref node "detailsUrl") (and (%ref node "isRequired") #t)
        (%ref node "checkSuite" "workflowRun" "workflow" "name") (%ref node "description"))))

(define (%repository host node)
  (let* ([full (%ref node "repository" "nameWithOwner")]
         [slash (let loop ([i 0]) (if (char=? (string-ref full i) #\/) i (loop (fx+ i 1))))])
    (git-forge/model:make-repository host (substring full 0 slash) (substring full (fx+ slash 1) (string-length full)))))

(define (%each node key proc)
  (and (%ref node key) (map proc (%nodes (%ref node key)))))

(define (%check-counts rollup)
  (let ([counts (append (vector->list (or (%ref rollup "contexts" "checkRunCountsByState") '#()))
                        (vector->list (or (%ref rollup "contexts" "statusContextCountsByState") '#())))])
    (define (count-of state)
      (fold-left (lambda (n entry)
                   (if (eq? (%word %check-states (%ref entry "state")) state) (+ n (%ref entry "count")) n))
        0 counts))
    (and (pair? counts)
         (list (+ (count-of 'passed) (count-of 'neutral))
               (count-of 'failed)
               (- (fold-left (lambda (n entry) (+ n (%ref entry "count"))) 0 counts) (count-of 'skipped))))))

;; A verdict stands over a later comment, so who only commented comes from the
;; latest reviews of all kinds; its author's replies to threads are no review
;; of it.
(define (%reviews node)
  (let* ([verdicts (or (%each node "latestOpinionatedReviews" %review) '())]
         [decided (map git-forge/model:review-author verdicts)]
         [author (%login node "author")])
    (append verdicts
      (filter (lambda (review)
                (and (eq? (git-forge/model:review-state review) 'commented)
                     (not (member (git-forge/model:review-author review) (cons author decided)))))
        (or (%each node "latestReviews" %review) '())))))

(define (%pull node)
  (let ([rollup (let ([heads (%nodes (%ref node "rollup"))])
                  (and (pair? heads) (%ref (car heads) "commit" "statusCheckRollup")))])
    (git-forge/model:make-pull
      (%ref node "baseRefName") (%ref node "baseRefOid") (%ref node "headRefName") (%ref node "headRefOid")
      (%ref node "headRepository" "nameWithOwner") (and (%ref node "maintainerCanModify") #t)
      (%ref node "repository" "defaultBranchRef" "name")
      (%word %decisions (%ref node "reviewDecision")) (%word %mergeable (%ref node "mergeable"))
      (%ref node "additions") (%ref node "deletions") (%ref node "changedFiles")
      (and rollup (%word %check-states (%ref rollup "state")))
      (and rollup (%check-counts rollup))
      (or (%each node "reviewRequests" %requested) '())
      (%reviews node)
      (%each node "reviewThreads" %thread-of)
      ;; A pull request with no checks has no connection of them.
      (and (%ref node "reviewThreads") (or (%each node "checks" %check-of) '()))
      (%each node "commits" (lambda (c) (%commit-of (%ref c "commit")))))))

(define (%topic host node)
  (let ([pull? (equal? (%ref node "__typename") "PullRequest")])
    (git-forge/model:make-topic (%repository host node) (%ref node "number") (%ref node "title")
      (%word %states (%ref node (if pull? "state" "issueState"))) (and (%ref node "isDraft") #t)
      (%login node "author") (%ref node "url") (%time (%ref node "createdAt")) (%time (%ref node "updatedAt"))
      (%ref node "body")
      (or (%each node "labels" (lambda (l) (cons (%ref l "name") (%ref l "color")))) '())
      (or (%each node "assignees" (lambda (a) (%ref a "login"))) '())
      (if pull? (%ref node "totalCommentsCount") (%ref node "comments" "totalCount"))
      (and pull? (%pull node))
      (%each node "timelineItems" %event)
      (and (%ref node "viewerDidAuthor") #t)
      (and (%ref node "locked") #t)
      (and (%ref node "repository" "isArchived") #t)
      (and (member (%ref node "repository" "viewerPermission") '("ADMIN" "MAINTAIN" "WRITE")) #t))))

(define (%read host datum document)
  (if (eq? (car datum) 'topic)
      (%topic host (%ref document "topic"))
      ;; A search also finds what is neither, which comes as an empty object.
      (map (lambda (node) (%topic host node)) (filter pair? (%nodes document)))))

(define (%address host)
  (let ([ghe? (let ([n (string-length host)])
                (and (fx> n 8) (string=? ".ghe.com" (substring host (fx- n 8) n))))])
    (cond
      [(string=? host "github.com") "https://api.github.com/graphql"]
      [ghe? (string-append "https://api." host "/graphql")]
      [else (string-append "https://" host "/api/graphql")])))

(tables:set! git-forge/backend:backends (forges:kind github)
  (git-forge/backend:make-backend "GitHub" git-forge/auth:trusted? %address git-forge/auth:token git-forge/auth:forget-token! %fetch %read
    (lambda (number) (string-append "refs/pull/" (number->string number) "/head"))
    %look %send))
