#!tuna
(plugin git-forge)
(import (git-forge failure) (git-forge model) (git-forge backend) (git-forge github) (git-forge store)
        (git-forge remote) (git-forge diff) (git-forge checkout) (git-forge auth) (git-forge rows) (git-forge page)
        (git) (git-mode) (git-status) (git-diff) (git-log) (git-branches) (git-worktrees) (diff) (diff-sections)
        (projects) (url) (ui) (buffers) (document) (views) (layout) (modes) (keys) (commands) (ask) (transient) (files)
        (faces) (web) (browse-url) (kill-ring) (tables) (options) (hooks))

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

;; An address made from a host name is read back, as a request reads it, so
;; that no odd name takes the token elsewhere. One of api-addresses is the
;; user's own to choose.
(define (%api-address backend host)
  (cond
    [(assoc host (api-addresses)) => cdr]
    [else
     (let* ([address ((git-forge/backend:backend-address backend) host)]
            [to (url-host (string->url address))])
       (unless (and to (member (host->string to) (list host (string-append "api." host))))
         (git-forge/failure:fail 'insecure (string-append "The token for " host " goes to no other host")))
       address)]))

(define (%fetch request cursor)
  (let* ([backend (%backend request)]
         [fetch (git-forge/backend:able backend (git-forge/backend:backend-fetch backend) "read")]
         [host (git-forge/model:host-name (%request-host request))]
         [address (%api-address backend host)]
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

(define %failures (make-hashtable string-hash string=?))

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
                            (if (eq? (car result) 'raised)
                                (hashtable-set! %failures (request-key request) (cdr result))
                                (hashtable-delete! %failures (request-key request)))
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

;;; Buffers that show what a forge holds

(options:define-option fetch-automatically? #t boolean?
  "Whether a status buffer asks the forge by itself, in the background, when its saved copy is older than refresh-age.")

(options:define-option refresh-age 300 (lambda (v) (and (fixnum? v) (fx> v 0)))
  "How many seconds old a saved copy may grow before a status buffer asks the forge again, and how long it waits after asking.")

;; A status buffer is refreshed after most Git commands, so when each request
;; was last asked by itself bounds how often it is asked.
(define %asked (make-hashtable string-hash string=?))

(define %drawn (make-weak-eq-hashtable))

(define %requests (make-hashtable string-hash string=?))

(define (%now) (time-second (current-time 'time-utc)))

(define (%draws! buffer redraw request)
  (let ([key (request-key request)]
        [entry (eq-hashtable-ref %drawn buffer (list redraw))])
    (unless (member key (cdr entry))
      (eq-hashtable-set! %drawn buffer (cons* redraw key (cdr entry))))))

(define (%ask-when-old! request)
  (when (fetch-automatically?)
    (let-values ([(value age) (saved request)])
      (let ([key (request-key request)] [now (%now)])
        (when (and (or (not age) (> age (refresh-age)))
                   (let ([asked (hashtable-ref %asked key #f)])
                     (or (not asked) (> (- now asked) (refresh-age)))))
          (hashtable-set! %asked key now)
          (refresh-in-background! request))))))

;; A status buffer outlives a removed worktree, where git cannot be run.
(define (%gone? b)
  (let ([r (buffers:with-buffer b (git-mode:repository))])
    (and r (not (file-directory? (git:repository-root r))))))

(define (%redraw-on-answer request condition)
  (let ([key (request-key request)])
    (let-values ([(buffers entries) (hashtable-entries %drawn)])
      (vector-for-each
        (lambda (b entry)
          (when (member key (cdr entry))
            (call-as-owner %self
              (lambda ()
                (spawn-task (lambda (restore) (when (and (buffers:live? b) (not (%gone? b))) ((car entry) b))))))))
        buffers entries)))
  (when (and condition (not (git-forge/failure:failure? condition)))
    (report condition)))

(define (%failure-words condition)
  (cond
    [(not (git-forge/failure:failure? condition))
     (call-with-string-output-port (lambda (port) (display-condition condition port)))]
    [(and (eq? (git-forge/failure:failure-kind condition) 'single-sign-on) (git-forge/failure:failure-detail condition))
     => (lambda (link) (string-append (condition-message condition) " " link))]
    [else (condition-message condition)]))

;; What only asks to be signed in is no fault to point at.
(define (%quiet-failure? condition)
  (and (git-forge/failure:failure? condition)
       (memq (git-forge/failure:failure-kind condition) '(no-gh signed-out token-refused))))

(define (%failure-line condition age)
  (if (%quiet-failure? condition)
      (git-forge/rows:line (git-forge/rows:shadow (%failure-words condition)))
      (git-forge/rows:line (git-mode:face-span faces:warning (%failure-words condition))
        (git-forge/rows:shadow
          (if age (string-append "  (saved " (git-mode:age (- (%now) age) #f) " ago)") "")))))

(define (%failure-lines requests)
  (cond
    [(find (lambda (r) (hashtable-ref %failures (request-key r) #f)) requests)
     => (lambda (request)
          (let-values ([(value age) (saved request)])
            (list (%failure-line (hashtable-ref %failures (request-key request) #f) age))))]
    [else '()]))

(define (%list-sections request title named? folded? empty?)
  (let-values ([(listing age) (saved request)])
    (if (and listing (or empty? (pair? (git-forge/model:listing-topics listing))))
        (let ([key (request-key request)])
          (hashtable-set! %requests key request)
          (list (git-forge/rows:rows-section key title listing named? folded?)))
        '())))

(define (%forge-of git-repository)
  (guard (c [(and (git-forge/failure:failure? c) (eq? (git-forge/failure:failure-kind c) 'unsupported)) #f])
    (let* ([base (repository git-repository)]
           [backend (tables:ref git-forge/backend:backends (git-forge/model:repository-kind base))])
      (and backend
           ((git-forge/backend:backend-trusted? backend)
             (git-forge/model:host-name (git-forge/model:repository-host base)))
           base))))

(define (%branch-request git-repository status)
  (let ([branch (git:status-branch status)])
    (and branch (git:status-head status) (branch-pull git-repository branch))))

;;; The status buffer

(define (%pull-header git-repository status)
  (let ([request (and (%forge-of git-repository) (%branch-request git-repository status))])
    (if request
        (begin
          (%draws! (buffers:current) git-mode:refresh-buffer request)
          (%ask-when-old! request)
          (let-values ([(value age) (saved request)])
            (if value (list (git-forge/rows:branch-line value)) '())))
        '())))

(define (%forge-sections git-repository status)
  (let ([base (%forge-of git-repository)])
    (if base
        (let* ([pull-list (pulls base)]
               [issue-list (issues base)]
               [branch (%branch-request git-repository status)])
          (for-each (lambda (request)
                      (%draws! (buffers:current) git-mode:refresh-buffer request)
                      (%ask-when-old! request))
            (list pull-list issue-list))
          (append
            (%failure-lines (cons* pull-list issue-list (if branch (list branch) '())))
            (%list-sections pull-list "Pull requests" #f #f #f)
            (%list-sections issue-list "Issues" #f #t #f)))
        '())))

;;; Pages and lists

(options:define-option %page #f (lambda (v) (or (not v) (list? v)))
  "The place and number of what a page shows, set locally.")

(options:define-option %lists-host #f (lambda (v) (or (not v) (git-forge/model:host? v)))
  "The host whose lists a buffer shows, set locally.")

(tables:define-table page-keymap "Keys in the page of a pull request or an issue.")

(hooks:define-hook page-mode-hook "Called in each page of a pull request or an issue as its mode is set.")

(modes:define-major-mode page-mode
  (parent git-mode:mode)
  (lighter "Forge")
  (keymap page-keymap)
  (hook page-mode-hook)
  (plugin-only #t))

(tables:define-table lists-keymap "Keys in the lists of your pull requests.")

(hooks:define-hook lists-mode-hook "Called in the lists of your pull requests as their mode is set.")

(modes:define-major-mode lists-mode
  (parent git-mode:mode)
  (lighter "Forge")
  (keymap lists-keymap)
  (hook lists-mode-hook)
  (plugin-only #t))

(buffers:define-kind %contents (content nodes))

(define (%set-local! b . pairs)
  (buffers:with-buffer b
    (call-as-owner %self (lambda () (apply options:set-local! pairs)))))

(define (%make-buffer name major-mode wrap?)
  (let ([b (buffers:make name (%contents '()))])
    (buffers:set-silent! b #t)
    (modes:set-major-mode major-mode b)
    (%set-local! b files:offer-save? #f views:wrap-lines wrap?)
    b))

(define (%write! b contents)
  (buffers:with-silent-edits b
    (buffers:reconcile! b (document:token (buffers:document b) 0) contents))
  (git-mode:protect! b))

(define (%show! b)
  (let ([from (buffers:current)])
    (if (and from (modes:derived? (modes:major-mode from) git-mode:mode))
        (layout:switch-to-buffer b)
        (layout:select! (layout:display-buffer b)))))

(define (%page-of b)
  (and b (eq? (modes:major-mode b) page-mode) (buffers:with-buffer b (%page))))

(define (%page-request page)
  (topic (git-forge/rows:place->repository (car page)) (cadr page)))

(define (%asking-line)
  (git-forge/rows:line (git-forge/rows:shadow "Asking the forge…")))

(define (%draw-page! b)
  (let* ([page (buffers:with-buffer b (%page))]
         [request (%page-request page)]
         [kind (car (car page))])
    (%draws! b %draw-page! request)
    (let-values ([(value age) (saved request)])
      (let ([failure (hashtable-ref %failures (request-key request) #f)])
        (%write! b
          (append
            (if failure (list (%failure-line failure age) (git-forge/rows:line "")) '())
            (cond
              [value (git-forge/page:sections value
                       (lambda (attributes label) (%reference-link (cons (cons 'kind kind) attributes) label)))]
              [failure '()]
              [else (list (%asking-line))])))))))

(define (%open-page! place number git-repository)
  (let* ([name (format "*git-forge: ~a/~a#~a*" (caddr place) (cadddr place) number)]
         [made (buffers:find name)]
         [b (or made (%make-buffer name page-mode #t))])
    (%set-local! b %page (list place number) git-mode:repository git-repository)
    (%draw-page! b)
    (unless made
      (for-each (lambda (v) (views:set-point! v 0)) (views:showing b)))
    (%show! b)
    (refresh-in-background! (%page-request (list place number)))))

(define %list-titles '("Waiting for my review" "Mine" "Assigned to me"))

(define (%draw-lists! b)
  (let ([requests (dashboard (buffers:with-buffer b (%lists-host)))])
    (for-each (lambda (request) (%draws! b %draw-lists! request)) requests)
    (let ([sections (apply append (map (lambda (request title) (%list-sections request title #t #f #t))
                                    requests %list-titles))]
          [failure (%failure-lines requests)])
      (%write! b
        (append failure
          (if (and (null? sections) (null? failure)) (list (%asking-line)) sections))))))

;;; What a command acts on

(define (%section-of types)
  (let ([v (views:current)])
    (and v (views:buffer v)
         (let up ([s (ui:section-at v)])
           (and s (if (memq (ui:section-type s) types) s (up (ui:section-parent s (views:buffer v)))))))))

(define (%attribute section name) (document:node-attribute section name #f))

(define (%repository-of b)
  (and (buffers:live? b) (buffers:with-buffer b (git-mode:repository))))

(define (%clone-of place)
  (let* ([wanted (git-forge/rows:place->repository place)]
         [holds? (lambda (r) (and r (git-forge/remote:named r wanted) r))])
    (or (holds? (git-mode:find-current-repository))
        (exists (lambda (b) (holds? (%repository-of b))) (buffers:all))
        (exists (lambda (root) (and (file-directory? root) (holds? (git:find-repository root))))
          (projects:known-roots)))))

(define (%branch-target)
  (let* ([git-repository (git-mode:find-current-repository)]
         [request (and git-repository (%forge-of git-repository)
                       (%branch-request git-repository (git:status git-repository)))])
    (and request
         (let*-values ([(value age) (saved request)]
                       [(value) (if age value (refresh request))])
           (and value
                (list (git-forge/rows:place (git-forge/model:topic-repository value))
                      (git-forge/model:topic-number value)))))))

(define (%listed-topics)
  (let* ([git-repository (git-mode:find-current-repository)]
         [base (and git-repository (%forge-of git-repository))]
         [host (%current-host)])
    (apply append
      (map (lambda (request)
             (let-values ([(listing age) (saved request)])
               (if listing (git-forge/model:listing-topics listing) '())))
        (append (if base (list (pulls base)) '()) (dashboard host))))))

(define (%current-host)
  (let* ([b (buffers:current)]
         [git-repository (git-mode:find-current-repository)]
         [base (and git-repository (%forge-of git-repository))])
    (or (and b (buffers:with-buffer b (%lists-host)))
        (and base (git-forge/model:repository-host base))
        (git-forge/model:make-host 'github "github.com"))))

(define (%index-of s c)
  (let loop ([i 0])
    (cond
      [(fx= i (string-length s)) #f]
      [(char=? (string-ref s i) c) i]
      [else (loop (fx+ i 1))])))

(define (%leading-number s)
  (let loop ([i 0])
    (if (and (fx< i (string-length s)) (char-numeric? (string-ref s i)))
        (loop (fx+ i 1))
        (and (fx> i 0) (string->number (substring s 0 i) 10)))))

(define (%parse-target answer)
  (let* ([mark (%index-of answer #\#)]
         [full (if mark (substring answer 0 mark) "")]
         [number (%leading-number (if mark (substring answer (fx+ mark 1) (string-length answer)) answer))]
         [slash (%index-of full #\/)])
    (unless number
      (error 'git-forge:visit-topic (string-append "Not a number of a pull request or issue: " answer)))
    (list
      (if slash
          (git-forge/rows:place
            (git-forge/model:make-repository (%current-host) (substring full 0 slash)
              (substring full (fx+ slash 1) (string-length full))))
          (git-forge/rows:place (repository (git-mode:current-repository))))
      number)))

(define (%read-target)
  (%parse-target
    (ask:line-with-candidates "Pull request or issue: "
      (map (lambda (t)
             (format "~a#~a  ~a" (git-forge/model:repository-full-name (git-forge/model:topic-repository t))
                     (git-forge/model:topic-number t) (git-forge/model:topic-title t)))
        (%listed-topics)))))

(define (%target)
  (cond
    [(%section-of '(forge-topic)) => (lambda (s) (list (%attribute s 'forge) (%attribute s 'number)))]
    [(%page-of (buffers:current))]
    [(%branch-target)]
    [else (%read-target)]))

(define (%need-clone who place)
  (or (%clone-of place)
      (error who (format "Tuna knows no clone of ~a/~a; clone it first" (caddr place) (cadddr place)))))

;; The saved copy stands in when the forge cannot be asked.
(define (%whole-topic place number)
  (let ([request (topic (git-forge/rows:place->repository place) number)])
    (guard (c [(git-forge/failure:failure? c)
               (let-values ([(value age) (saved request)])
                 (or value (raise c)))])
      (refresh request))))

(define (%pull-topic who place number)
  (let ([value (%whole-topic place number)])
    (unless (git-forge/model:topic-pull value)
      (error who (format "#~a is an issue, which has no diff or checkout" number)))
    value))

(define (%cut text width)
  (if (> (string-length text) width) (string-append (substring text 0 (- width 1)) "…") text))

(define (%diff-buffer git-repository value)
  (let* ([range (diff-range git-repository value)]
         [b (git-diff:show-locked git-repository (git-diff:range-spec range)
              (buffers:with-buffer (buffers:current) (git:diff-arguments)))]
         [name (format "*git-diff: ~a #~a ~a*" (git:repository-name git-repository)
                       (git-forge/model:topic-number value) (%cut (git-forge/model:topic-title value) 50))])
    (unless (buffers:find name)
      (buffers:rename! b name))
    b))

(define (%address value)
  (git-forge/model:topic-url value))

(define (%address-at-point)
  (let* ([v (views:current)] [b (and v (views:buffer v))])
    (let-values ([(start end) (if b (browse-url:url-at b (views:point v)) (values #f #f))])
      (cond
        [start (document:text (buffers:document b) start end)]
        [(%section-of '(forge-check)) => (lambda (s) (%attribute s 'url))]
        [(and (%page-of b) (%section-of '(commit)))
         => (lambda (s)
              (let ([place (car (%page-of b))])
                (format "https://~a/~a/~a/commit/~a" (cadr place) (caddr place) (cadddr place) (ui:section-value s))))]
        [else
         (let-values ([(place number) (apply values (%target))])
           (cond
             [(%section-of '(forge-topic forge-page)) => ui:section-value]
             [else (%address (%whole-topic place number))]))]))))

;;; Commands

(commands:define-command (visit-topic)
  "Shows the page of the pull request or issue at point, else of the page or the current branch, else of the one asked for."
  (let-values ([(place number) (apply values (%target))])
    (%open-page! place number (%clone-of place))))

(commands:define-command (diff-pull)
  "Shows the diff of the pull request at point, else of the page's or the current branch's, else of the one asked for."
  (let-values ([(place number) (apply values (%target))])
    (let ([git-repository (%need-clone 'git-forge:diff-pull place)])
      (%show! (%diff-buffer git-repository (%pull-topic 'git-forge:diff-pull place number))))))

(commands:define-command (checkout-pull)
  "Checks out the pull request at point, else the page's or the current branch's, else the one asked for."
  (let-values ([(place number) (apply values (%target))])
    (let ([git-repository (%need-clone 'git-forge:checkout-pull place)])
      (let-values ([(branch folder) (checkout git-repository (%pull-topic 'git-forge:checkout-pull place number))])
        (git-mode:refresh-repository git-repository)
        (ask:message (format "Checked out #~a as ~a" number branch))))))

(define (%read-worktree-folder git-repository number branch)
  (let ([root (git:repository-root git-repository)]
        [current (git-mode:find-current-repository)]
        [question (format "Check out #~a in new worktree: " number)])
    (files:expanded-path
      (if (and current (string=? (git:repository-root current) root))
          ((git-worktrees:read-folder) question branch)
          (ask:new-file-name question (string-append (path-parent (%without-slash root)) "/")
            (string-append (path-last (%without-slash root)) "_pr-" (number->string number))))
      (%without-slash root))))

(define (%without-slash path)
  (let ([n (string-length path)])
    (if (and (fx> n 1) (char=? (string-ref path (fx- n 1)) #\/)) (substring path 0 (fx- n 1)) path)))

(commands:define-command (checkout-pull-in-worktree)
  "Checks out the pull request at point, else the page's or the current branch's, else the one asked for, in a new worktree and shows its status."
  (let-values ([(place number) (apply values (%target))])
    (let* ([git-repository (%need-clone 'git-forge:checkout-pull-in-worktree place)]
           [value (%pull-topic 'git-forge:checkout-pull-in-worktree place number)]
           [folder (%read-worktree-folder git-repository number
                     (git-forge/checkout:branch-for git-repository value (%head-ref value)))])
      (let-values ([(branch where) (checkout-in-worktree git-repository value folder)])
        (git-mode:refresh-repository git-repository)
        (git-status:show-in-selected-view (git:find-repository where))
        (ask:message (format "Checked out #~a as ~a in ~a" number branch where))))))

(commands:define-command (browse-topic)
  "Opens the web page of what is at point: an address, a check, a commit, else the pull request or issue."
  (browse-url:open (%address-at-point) (web:current-client)))

(commands:define-command (copy-address)
  "Copies the web address of what git-forge:browse-topic opens and says it."
  (let ([address (%address-at-point)])
    (kill-ring:push! (list address))
    (ask:message address)))

(commands:define-command (show-lists)
  "Shows the pull requests that wait for your review, your own, and what is assigned to you, across repositories."
  (let* ([host (%current-host)]
         [b (or (buffers:find "*git-forge*") (%make-buffer "*git-forge*" lists-mode #f))])
    (%set-local! b %lists-host host)
    (%draw-lists! b)
    (%show! b)
    (for-each refresh-in-background! (dashboard host))))

(commands:define-command (fetch-now)
  "Asks the forge now for what the buffer shows."
  (let ([b (buffers:current)])
    (cond
      [(%page-of b) => (lambda (page) (refresh-in-background! (%page-request page)))]
      [(eq? (modes:major-mode b) lists-mode)
       (for-each refresh-in-background! (dashboard (buffers:with-buffer b (%lists-host))))]
      [else
       (let* ([git-repository (git-mode:current-repository)]
              [base (repository git-repository)]
              [branch (%branch-request git-repository (git:status git-repository))])
         (for-each (lambda (request)
                     (%draws! b git-mode:refresh-buffer request)
                     (refresh-in-background! request))
           (cons* (pulls base) (issues base) (if branch (list branch) '()))))]))
  (ask:message "Asking the forge…"))

(commands:define-command (more-rows)
  "Brings the next rows of the list at point."
  (let ([section (%section-of '(forge-more))])
    (unless section
      (error 'git-forge:more-rows "No list at point"))
    (more (hashtable-ref %requests (ui:section-value section) #f))))

(define (%goto-old-line b path line)
  (let* ([file (find (lambda (s) (and (eq? (ui:section-type s) 'file) (equal? (ui:section-value s) path)))
                 (ui:top-sections b))]
         [found
           (and file
                (exists
                  (lambda (hunk-section)
                    (and (eq? (ui:section-type hunk-section) 'hunk)
                         (let ([hunk (diff-sections:hunk hunk-section)])
                           (let loop ([i 0])
                             (and (fx< i (vector-length (diff:hunk-lines hunk)))
                                  (let-values ([(old new) (diff:line-numbers hunk i)])
                                    (if (eqv? old line)
                                        (cons hunk-section i)
                                        (loop (fx+ i 1)))))))))
                  (ui:section-children file)))])
    (and found
         (let ([hunk-section (car found)] [at #f])
           (document:for-each-child hunk-section (document:node-start hunk-section) (document:node-end hunk-section)
             (lambda (child start)
               (when (and (not at) (document:node? child) (eqv? (cdr found) (document:node-attribute child 'index #f)))
                 (set! at start))))
           (for-each (lambda (v)
                       (ui:show-section! v file)
                       (ui:show-section! v hunk-section)
                       (views:set-point! v at))
             (views:showing b))
           #t))))

(commands:define-command (visit-thread)
  "On a review thread of a page, shows its line in the pull request's diff; elsewhere as git-mode:visit-thing."
  (let ([thread (%section-of '(forge-thread))]
        [page (%page-of (buffers:current))])
    (if (not (and thread page))
        (git-mode:visit-thing)
        (let* ([place (car page)] [number (cadr page)]
               [path (%attribute thread 'path)]
               [line (%attribute thread 'line)]
               [whole-file? (eq? (%attribute thread 'subject) 'file)]
               [git-repository (%need-clone 'git-forge:visit-thread place)]
               [b (%diff-buffer git-repository (%pull-topic 'git-forge:visit-thread place number))])
          (%show! b)
          (cond
            ;; A line before every hunk is the file's heading.
            [whole-file? (git-diff:goto-file-position b path 0 0)]
            [(not line) (ask:message (format "The line of ~a this thread was on is gone from the diff" path))]
            [(eq? (%attribute thread 'side) 'old)
             (unless (%goto-old-line b path line)
               (ask:message (format "Line ~a of ~a is not in the diff" line path)))]
            [else (git-diff:goto-file-position b path line 0)])))))

(commands:define-command (visit-commit)
  "Shows the commit at point of a pull request's page, fetching it first."
  (let ([section (%section-of '(commit))]
        [page (%page-of (buffers:current))])
    (unless (and section page)
      (error 'git-forge:visit-commit "No commit of a page at point"))
    (let* ([place (car page)]
           [oid (ui:section-value section)]
           [git-repository (%need-clone 'git-forge:visit-commit place)])
      (unless (git:resolve-commit git-repository oid)
        (diff-range git-repository (%pull-topic 'git-forge:visit-commit place (cadr page))))
      (%show! (git-diff:show-revision git-repository oid
                (buffers:with-buffer (buffers:current) (git:diff-arguments)))))))

(commands:define-command (open-reference [link (ui:pushed-button)])
  "Shows the page of the pull request or issue that the reference pushed names."
  (let* ([full (document:node-attribute link 'repository)]
         [slash (%index-of full #\/)]
         [place (git-forge/rows:place
                  (git-forge/model:make-repository
                    (git-forge/model:make-host (document:node-attribute link 'kind) (document:node-attribute link 'host))
                    (substring full 0 slash) (substring full (fx+ slash 1) (string-length full))))])
    (%open-page! place (document:node-attribute link 'number) (%clone-of place))))

(ui:define-link %reference-link open-reference)

(transient:define-menu menu "The pull requests and issues of a forge." (title "Forge"))

(commands:define-command (show-menu)
  "Shows the menu of pull requests and issues."
  (transient:show! menu))

(transient:add! menu "Pull request or issue"
  (transient:command "v" "Visit page" visit-topic)
  (transient:command "d" "Diff" diff-pull)
  (transient:command "c" "Check out" checkout-pull)
  (transient:command "w" "Check out in new worktree" checkout-pull-in-worktree)
  (transient:command "o" "Open web page" browse-topic)
  (transient:command "y" "Copy address" copy-address))
(transient:add! menu "Forge"
  (transient:command "l" "Lists across repositories" show-lists)
  (transient:command "g" "Ask the forge now" fetch-now))
(transient:add! git-mode:dispatch-menu #f (transient:command "N" "Forge" show-menu))
(keys:bind! git-mode:keymap "N" show-menu)

(for-each
  (lambda (keys)
    (keys:remap! keys git-mode:browse-thing browse-topic)
    (keys:remap! keys git-mode:copy-thing copy-address))
  (list git-forge/rows:topic-section-keys git-forge/page:check-section-keys git-forge/page:commit-section-keys
        page-keymap lists-keymap))
(keys:remap! git-forge/rows:topic-section-keys git-mode:visit-thing visit-topic)
(keys:remap! git-forge/rows:more-section-keys git-mode:visit-thing more-rows)
(keys:remap! git-forge/page:check-section-keys git-mode:visit-thing browse-topic)
(keys:remap! git-forge/page:commit-section-keys git-mode:visit-thing visit-commit)
(keys:remap! git-forge/page:thread-section-keys git-mode:visit-thing visit-thread)
(keys:remap! git-forge/page:entry-section-keys git-mode:visit-thing visit-thread)
(keys:bind! page-keymap "g" fetch-now)
(keys:bind! lists-keymap "g" fetch-now)

(tables:set! web:stylesheets 'git-forge "git-forge/git-forge.css")
(tables:set! git-mode:margins page-mode
  (git-mode:margin-settings (git-mode:margin-parts shown) (git-mode:margin-style age) 18))
(hooks:add! git-status:headers %pull-header 25)
(hooks:add! git-status:sections %forge-sections 100)
(hooks:add! git-log:hidden-refs (lambda (git-repository) '("refs/forge/*")))
(hooks:add! refreshed %redraw-on-answer)

(hooks:add! git-branches:refs-shown?
  (lambda (full-name) (not (%after-prefix full-name "refs/forge/"))))

(on-exit git-forge/store:close!)
