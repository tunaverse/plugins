#!tuna
(plugin git-forge)
(import (git-forge failure) (git-forge model) (git-forge backend) (git-forge github) (git-forge store)
        (git-forge remote) (git-forge diff) (git-forge checkout) (git-forge auth)
        (git) (git-branches) (options) (hooks))

(define %self (current-owner))

(define (%addresses? v)
  (and (list? v) (for-all (lambda (e) (and (pair? e) (string? (car e)) (string? (cdr e)))) v)))

(options:define-option api-addresses '() %addresses?
  "Pairs of a host and the address of its API, for a server whose API is not where its forge puts it. The token goes over HTTPS only, or to this computer.")

(options:define-option review-requested-search "is:open is:pr archived:false review-requested:@me sort:updated-desc" string?
  "The search whose pull requests wait for your review.")

(options:define-option authored-search "is:open is:pr archived:false author:@me sort:updated-desc" string?
  "The search for your own pull requests.")

(options:define-option assigned-search "is:open archived:false assignee:@me sort:updated-desc" string?
  "The search for the pull requests and issues assigned to you.")

(hooks:define-hook refreshed
  "Called with a request and #f after its saved copy is brought up to date, or with the request and the condition that stopped that.")

;; A request is what can be read from a host, saved, and read again. DATUM
;; names it to the host's backend, and SELECT picks the value from what the
;; backend reads.
(define-record-type (request %make-request request?)
  (sealed #t)
  (fields (immutable host %request-host) (immutable datum %request-datum) (immutable select %request-select)))

(define (%plain-request host datum) (%make-request host datum (lambda (value) value)))

(define (request-key request)
  "Returns a string that is the same for two requests for one thing."
  (%check-request 'git-forge:request-key request)
  (format "~a ~s" (git-forge/model:host-name (%request-host request)) (%request-datum request)))

(define (%check-request who v)
  (unless (request? v)
    (assertion-violation who "not a git-forge:request" v)))

(define (%check-repository who v)
  (unless (git-forge/model:repository? v)
    (assertion-violation who "not a repository of a forge" v)))

(define (repository git-repository)
  "Returns the repository on a forge that a pull request from GIT-REPOSITORY would go to."
  (git-forge/remote:base git-repository))

(define (%of-repository who kind repository . more)
  (%check-repository who repository)
  (%plain-request (git-forge/model:repository-host repository)
    (cons* kind (git-forge/model:repository-owner repository) (git-forge/model:repository-name repository) more)))

(define (pulls repository)
  "Returns the request for REPOSITORY's open pull requests, the last updated first."
  (%of-repository 'git-forge:pulls 'pulls repository))

(define (issues repository)
  "Returns the request for REPOSITORY's open issues, the last updated first."
  (%of-repository 'git-forge:issues 'issues repository))

(define (topic repository number)
  "Returns the request for the pull request or issue NUMBER of REPOSITORY, whole."
  (unless (and (fixnum? number) (fx> number 0))
    (assertion-violation 'git-forge:topic "not a number of a pull request or issue" number))
  (%of-repository 'git-forge:topic 'topic repository number))

(define (search host query)
  "Returns the request for what the search QUERY finds on HOST, a git-forge/model:host."
  (unless (git-forge/model:host? host)
    (assertion-violation 'git-forge:search "not a host" host))
  (unless (string? query)
    (assertion-violation 'git-forge:search "not a string" query))
  (%plain-request host (list 'search query)))

(define (dashboard host)
  "Returns the requests for the pull requests that wait for your review on HOST, for your own, and for what is assigned to you."
  (list (search host (review-requested-search)) (search host (authored-search)) (search host (assigned-search))))

(define (%setting git-repository branch key)
  (git:config git-repository (string-append "branch." branch "." key)))

(define (%after-prefix s prefix)
  (and s (fx>= (string-length s) (string-length prefix)) (string=? prefix (substring s 0 (string-length prefix)))
       (substring s (string-length prefix) (string-length s))))

(define (%pull-number git-repository branch)
  (cond
    [(%after-prefix (%setting git-repository branch "merge") "refs/pull/")
     => (lambda (rest)
          (let loop ([i 0])
            (cond
              [(fx= i (string-length rest)) #f]
              [(char=? (string-ref rest i) #\/) (string->number (substring rest 0 i) 10)]
              [else (loop (fx+ i 1))])))]
    [(%setting git-repository branch "forgePull")
     => (lambda (identity)
          (let loop ([i (fx- (string-length identity) 1)])
            (cond
              [(fx< i 0) #f]
              [(char=? (string-ref identity i) #\#)
               (string->number (substring identity (fx+ i 1) (string-length identity)) 10)]
              [else (loop (fx- i 1))])))]
    [else #f]))

;; As gh: the branch pushed to is the upstream's name only under push.default
;; upstream or tracking, or in a fork's branch checked out as OWNER/NAME.
(define (%head-name git-repository branch)
  (let ([merge (%after-prefix (%setting git-repository branch "merge") "refs/heads/")])
    (if (and merge
             (or (member (git:config git-repository "push.default") '("upstream" "tracking"))
                 (let ([n (string-length branch)] [m (string-length merge)])
                   (and (fx> n m) (string=? (string-append "/" merge) (substring branch (fx- n m 1) n))))))
        merge
        branch)))

(define (%head-owner git-repository branch base)
  (let* ([setting (or (%setting git-repository branch "pushRemote")
                      (git:config git-repository "remote.pushDefault")
                      (%setting git-repository branch "remote"))]
         [from (and setting
                    (git-forge/remote:parse
                      (if (member setting (git:remotes git-repository))
                          (git-forge/remote:url git-repository setting)
                          setting)))])
    (git-forge/model:repository-owner (or from base))))

(define (%pick owner default-branch? topics)
  (let* ([mine (filter (lambda (t)
                         (let ([head (git-forge/model:pull-head-repository (git-forge/model:topic-pull t))])
                           (and head
                                (let ([n (string-length owner)])
                                  (and (fx> (string-length head) n) (string-ci=? owner (substring head 0 n))
                                       (char=? (string-ref head n) #\/))))))
                 topics)]
         [open (find (lambda (t) (eq? (git-forge/model:topic-state t) 'open)) mine)])
    ;; A closed pull request from the default branch is no news of it.
    (or open (and (not default-branch?) (pair? mine) (car mine)))))

(define (branch-pull git-repository branch)
  "Returns the request for the pull request of BRANCH, a local branch of GIT-REPOSITORY, whose value is a topic or #f."
  (unless (string? branch)
    (assertion-violation 'git-forge:branch-pull "not a branch's name" branch))
  (let ([base (repository git-repository)])
    (cond
      [(%pull-number git-repository branch)
       => (lambda (number) (topic base number))]
      [else
       (let ([owner (%head-owner git-repository branch base)]
             [default-branch? (and (member branch '("main" "master")) #t)])
         (%make-request (git-forge/model:repository-host base)
           (list 'branch (git-forge/model:repository-owner base) (git-forge/model:repository-name base)
                 (%head-name git-repository branch) owner)
           (lambda (topics) (%pick owner default-branch? topics))))])))

(define (%backend request)
  (git-forge/backend:backend-for (git-forge/model:host-kind (%request-host request))))

(define (%value request document)
  (let ([value ((git-forge/backend:able (%backend request) (git-forge/backend:backend-read (%backend request)) "read")
                (%request-host request) (%request-datum request) document)])
    (if (eq? (car (%request-datum request)) 'topic)
        value
        ((%request-select request) value))))

(define (%key-of request) (format "~s" (%request-datum request)))

(define (%load request)
  (git-forge/store:load (git-forge/model:host-name (%request-host request)) (%key-of request)))

(define (%save! request document)
  (git-forge/store:save! (git-forge/model:host-name (%request-host request)) (%key-of request) document))

(define (%member document key)
  (let ([entry (assoc key document)])
    (and entry (not (eq? (cdr entry) 'null)) (cdr entry))))

(define (%listing? request) (memq (car (%request-datum request)) '(pulls issues search)))

(define (%wrap request document)
  (let ([value (%value request document)])
    (if (%listing? request)
        (git-forge/model:make-listing value (or (%member document "total") (length value))
          (%member document "more") (%member document "partial"))
        value)))

(define (saved request)
  "Returns the saved copy of REQUEST's value and its age in seconds, or #f and #f when there is none. A list's value is a git-forge/model:listing."
  (%check-request 'git-forge:saved request)
  (let-values ([(document fetched) (%load request)])
    (if document
        (values (%wrap request document) (max 0 (- (time-second (current-time 'time-utc)) fetched)))
        (values #f #f))))

;; The request is made on a thread of its own, so the page stays usable.
(define (%on-thread thunk)
  (let-values ([(how detail)
                (join-task
                  (fork-task
                    (lambda (restore)
                      (guard (c [(not (warning-only? c)) (cons 'raised c)])
                        (cons 'returned (thunk))))))])
    (cond
      [(not (eq? how 'returned)) (errorf 'git-forge "the request was ~a" how)]
      [(eq? (car (car detail)) 'raised) (raise (cdr (car detail)))]
      [else (cdr (car detail))])))

(define (%fetch request cursor)
  (let* ([backend (%backend request)]
         [fetch (git-forge/backend:able backend (git-forge/backend:backend-fetch backend) "read")]
         [host (git-forge/model:host-name (%request-host request))]
         [address (cond [(assoc host (api-addresses)) => cdr]
                        [else ((git-forge/backend:backend-address backend) host)])]
         [credential ((git-forge/backend:backend-sign-in backend) host)])
    (guard (c [(and (git-forge/failure:failure? c) (eq? (git-forge/failure:failure-kind c) 'token-refused))
               ((git-forge/backend:backend-refused backend) host)
               (raise c)])
      (%on-thread (lambda () (fetch credential address host (%request-datum request) cursor))))))

(define (%rows document) (vector-length (or (%member document "nodes") '#())))

(define (%next request document)
  (let ([page (%fetch request (%member document "cursor"))])
    (map (lambda (entry)
           (cond
             [(string=? (car entry) "nodes")
              (cons "nodes" (list->vector (append (vector->list (%member document "nodes")) (vector->list (cdr entry)))))]
             [(string=? (car entry) "partial")
              (cons "partial" (or (cdr entry) (%member document "partial")))]
             [else entry]))
      page)))

;; A list the user asked for more of stays that long.
(define (%first request)
  (let ([rows (if (%listing? request)
                  (let-values ([(document fetched) (%load request)])
                    (if document (%rows document) 0))
                  0)])
    (let loop ([document (%fetch request #f)])
      (if (and (%listing? request) (%member document "more") (< (%rows document) rows))
          (loop (%next request document))
          document))))

(define %in-flight (make-hashtable string-hash string=?))

;; One task of the plugin's own for each request under way, so two callers
;; share it and one who quits does not end it for the other.
(define (%start! request key document-of)
  (or (hashtable-ref %in-flight key #f)
      (let ([task (call-as-owner %self
                    (lambda ()
                      (spawn-task
                        (lambda (restore)
                          (let ([result (guard (c [(not (warning-only? c)) (cons 'raised c)])
                                          (let ([document (document-of)])
                                            (%save! request document)
                                            (cons 'returned document)))])
                            (hashtable-delete! %in-flight key)
                            (refreshed request (and (eq? (car result) 'raised) (cdr result)))
                            result)))))])
        (hashtable-set! %in-flight key task)
        task)))

(define (%await task request)
  (let-values ([(how detail) (join-task task)])
    (unless (eq? how 'returned)
      (errorf 'git-forge "the request was ~a" how))
    (let ([result (car detail)])
      (when (eq? (car result) 'raised)
        (raise (cdr result)))
      (%wrap request (cdr result)))))

(define (%refresh! request)
  (%start! request (request-key request) (lambda () (%first request))))

(define (refresh request)
  "Fetches REQUEST's value, saves it and returns it, pausing the calling task; a failure raises a git-forge/failure:&failure and keeps the saved copy."
  (%check-request 'git-forge:refresh request)
  (%await (%refresh! request) request))

(define (refresh-in-background! request)
  "Brings the saved copy of REQUEST up to date and returns at once; git-forge:refreshed says when."
  (%check-request 'git-forge:refresh-in-background! request)
  (%refresh! request)
  (void))

(define (more request)
  "Fetches the next rows of the saved list REQUEST, saves the longer list and returns it."
  (%check-request 'git-forge:more request)
  (unless (%listing? request)
    (assertion-violation 'git-forge:more "not a request for a list" request))
  (%await
    (%start! request (string-append (request-key request) " more")
      (lambda ()
        (let-values ([(document fetched) (%load request)])
          (cond
            [(not document) (%fetch request #f)]
            [(%member document "more") (%next request document)]
            [else document]))))
    request))

(define (%remote-of who git-repository topic)
  (or (git-forge/remote:named git-repository (git-forge/model:topic-repository topic))
      (git-forge/failure:fail 'checkout
        (string-append "No remote of this repository is "
                       (git-forge/model:repository-full-name (git-forge/model:topic-repository topic))))))

(define (%head-ref topic)
  (let ([backend (git-forge/backend:backend-for (git-forge/model:repository-kind (git-forge/model:topic-repository topic)))])
    ((git-forge/backend:able backend (git-forge/backend:backend-pull-ref backend) "give a pull request's commits")
     (git-forge/model:topic-number topic))))

(define (%check-pull who topic)
  (unless (and (git-forge/model:topic? topic) (git-forge/model:topic-pull topic))
    (assertion-violation who "not a pull request" topic)))

(define (diff-range git-repository topic)
  "Fetches the commits of the pull request TOPIC and returns the range of its diff, which git-diff:range shows."
  (%check-pull 'git-forge:diff-range topic)
  (git-forge/diff:range git-repository (%remote-of 'git-forge:diff-range git-repository topic) topic (%head-ref topic)))

(define (checkout git-repository topic)
  "Checks the pull request TOPIC out in GIT-REPOSITORY and returns its branch and the worktree's folder."
  (%check-pull 'git-forge:checkout topic)
  (git-forge/checkout:checkout git-repository (%remote-of 'git-forge:checkout git-repository topic) topic
    (%head-ref topic) #f))

(define (checkout-in-worktree git-repository topic folder)
  "Checks the pull request TOPIC out in a new worktree of GIT-REPOSITORY at FOLDER, or goes to the worktree its branch is in, and returns its branch and that folder."
  (%check-pull 'git-forge:checkout-in-worktree topic)
  (unless (and (string? folder) (fx> (string-length folder) 0) (char=? (string-ref folder 0) #\/))
    (assertion-violation 'git-forge:checkout-in-worktree "not an absolute path" folder))
  (git-forge/checkout:checkout git-repository (%remote-of 'git-forge:checkout-in-worktree git-repository topic) topic
    (%head-ref topic) folder))

(hooks:add! git-branches:refs-shown?
  (lambda (full-name) (not (%after-prefix full-name "refs/forge/"))))

(on-exit git-forge/store:close!)
