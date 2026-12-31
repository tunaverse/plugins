#!tuna
(plugin git-forge)
(import (git-forge failure) (git-forge model) (git-forge backend) (git-forge github) (git-forge store)
        (git-forge remote) (git-forge diff) (git-forge checkout) (git-forge auth) (git-forge rows) (git-forge page)
        (git-forge drafts) (git-forge deliver) (git-forge answer) (header-line) (markdown) (timers) (haml)
        (git) (git-mode) (git-status) (git-diff) (git-log) (git-branches) (git-worktrees) (diff) (diff-sections)
        (projects) (url) (ui) (buffers) (document) (views) (layout) (modes) (keys) (commands) (ask) (transient) (files)
        (ending) (faces) (web) (browse-url) (kill-ring) (tables) (options) (hooks))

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

;; Calls (PROC BACKEND CREDENTIAL ADDRESS HOST) on a thread of its own, for
;; MODEL-HOST's forge.
(define (%ask-forge model-host proc)
  (let* ([backend (git-forge/backend:backend-for (git-forge/model:host-kind model-host))]
         [host (git-forge/model:host-name model-host)]
         [address (%api-address backend host)]
         [credential ((git-forge/backend:backend-sign-in backend) host)])
    (guard (c [(and (git-forge/failure:failure? c) (eq? (git-forge/failure:failure-kind c) 'token-refused))
               ((git-forge/backend:backend-refused backend) host)
               (raise c)])
      (%on-thread (lambda () (proc backend credential address host))))))

(define (%fetch request cursor)
  (%ask-forge (%request-host request)
    (lambda (backend credential address host)
      ((git-forge/backend:able backend (git-forge/backend:backend-fetch backend) "read")
        credential address host (%request-datum request) cursor))))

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

;; Draws again each buffer whose entry in %drawn (DRAW? KEYS) takes.
(define (%redraw! draw?)
  (let-values ([(buffers entries) (hashtable-entries %drawn)])
    (vector-for-each
      (lambda (b entry)
        (when (draw? (cdr entry))
          (call-as-owner %self
            (lambda ()
              (spawn-task (lambda (restore) (when (and (buffers:live? b) (not (%gone? b))) ((car entry) b))))))))
      buffers entries)))

(define (%redraw-on-answer request condition)
  (let ([key (request-key request)])
    (%redraw! (lambda (keys) (member key keys))))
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

(options:define-option %diffed #f (lambda (v) (or (not v) (list? v)))
  "The place and number of the pull request a diff shows, set locally.")

(options:define-option %opened-from-clone? #f boolean?
  "Whether the clone of a page or a diff is that of the buffer it was opened from, set locally.")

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
      (let ([failure (hashtable-ref %failures (request-key request) #f)]
            [answering (%answer-lines value (car page) (cadr page))])
        (%write! b
          (append
            (if failure (list (%failure-line failure age) (git-forge/rows:line "")) '())
            (cond
              [value (git-forge/page:sections value
                       (lambda (attributes label) (%reference-link (cons (cons 'kind kind) attributes) label))
                       answering)]
              [failure answering]
              [else (cons (%asking-line) answering)])))))))

(define (%open-page! place number)
  (let* ([given (%given-clone place)]
         [git-repository (or given (%clone-of place))]
         [name (format "*git-forge: ~a/~a#~a*" (caddr place) (cadddr place) number)]
         [made (buffers:find name)]
         [b (or made (%make-buffer name page-mode #t))])
    (%set-local! b %page (list place number) git-mode:repository git-repository %opened-from-clone? (and given #t))
    (%draw-page! b)
    (unless made
      (for-each (lambda (v) (views:set-point! v 0)) (views:showing b)))
    (%show! b)
    (%read-page! place number)))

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

(define (%holding git-repository place)
  (and git-repository
       (file-directory? (git:repository-root git-repository))
       (git-forge/remote:named git-repository (git-forge/rows:place->repository place))
       git-repository))

(define (%known-clone root place)
  (and (file-directory? root) (%holding (git:find-repository root) place)))

(define (%clone-of place)
  (or (%holding (git-mode:find-current-repository) place)
      (exists (lambda (b) (%holding (%repository-of b) place)) (buffers:all))
      (exists (lambda (root) (%known-clone root place)) (projects:known-roots))))

;; The clone of the buffer a command is given in, which a checkout may move
;; without asking. The lists are in none, and a page or a diff only in one it
;; was opened from: any other is this plugin's choice.
(define (%given-clone place)
  (let ([b (buffers:current)])
    (cond
      [(and b (eq? (modes:major-mode b) lists-mode)) #f]
      [(and b (or (%page-of b) (buffers:with-buffer b (%diffed))))
       (and (buffers:with-buffer b (%opened-from-clone?)) (%holding (%repository-of b) place))]
      [else (%holding (git-mode:find-current-repository) place)])))

(define (%clones place)
  (let loop ([found (append (list (%holding (git-mode:find-current-repository) place))
                      (map (lambda (b) (%holding (%repository-of b) place)) (buffers:all))
                      (map (lambda (root) (%known-clone root place)) (projects:known-roots)))]
             [clones '()])
    (cond
      [(null? found) (reverse clones)]
      [(and (car found)
            (not (exists (lambda (c) (string=? (git:repository-root c) (git:repository-root (car found)))) clones)))
       (loop (cdr found) (cons (car found) clones))]
      [else (loop (cdr found) clones)])))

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

(define (%latest-first topics)
  (list-sort (lambda (a b) (> (git-forge/model:topic-updated a) (git-forge/model:topic-updated b)))
    (fold-right (lambda (t rest)
                  (cons t (remp (lambda (u) (string=? (git-forge/model:topic-url u) (git-forge/model:topic-url t))) rest)))
      '()
      topics)))

(define (%listed-topics)
  (let* ([git-repository (git-mode:find-current-repository)]
         [base (and git-repository (%forge-of git-repository))]
         [host (%current-host)])
    (%latest-first
      (apply append
        (map (lambda (request)
               (let-values ([(listing age) (saved request)])
                 (if listing (git-forge/model:listing-topics listing) '())))
          (append (if base (list (pulls base)) '()) (dashboard host)))))))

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

(define (%contains-ci? s part)
  (let ([n (string-length s)] [m (string-length part)])
    (let loop ([i 0])
      (and (fx<= (fx+ i m) n) (or (string-ci=? part (substring s i (fx+ i m))) (loop (fx+ i 1)))))))

(define (%words s)
  (let loop ([i (fx- (string-length s) 1)] [end (string-length s)] [words '()])
    (define (with-word) (if (fx< (fx+ i 1) end) (cons (substring s (fx+ i 1) end) words) words))
    (cond
      [(fx< i 0) (with-word)]
      [(char=? (string-ref s i) #\space) (loop (fx- i 1) i (with-word))]
      [else (loop (fx- i 1) end words)])))

;; A list of candidates is shown in completion's own order; what a procedure
;; offers keeps its order, and matches by itself.
(define (%offered candidates)
  (lambda (input)
    (let ([words (%words input)])
      (filter (lambda (c) (for-all (lambda (w) (%contains-ci? c w)) words)) candidates))))

(define (%read-target pulls-only?)
  (%parse-target
    (ask:line-with-candidates (if pulls-only? "Pull request: " "Pull request or issue: ")
      (%offered
        (map (lambda (t)
               (format "~a#~a  ~a" (git-forge/model:repository-full-name (git-forge/model:topic-repository t))
                       (git-forge/model:topic-number t) (git-forge/model:topic-title t)))
          (filter (lambda (t) (or (not pulls-only?) (git-forge/model:topic-pull t))) (%listed-topics)))))))

(define (%target pulls-only?)
  (cond
    [(%section-of '(forge-topic)) => (lambda (s) (list (%attribute s 'forge) (%attribute s 'number)))]
    [(%page-of (buffers:current))]
    [(buffers:with-buffer (buffers:current) (%diffed))]
    [(%message-of (buffers:current)) => (lambda (m) (list (car m) (cadr m)))]
    [(%branch-target)]
    [else (%read-target pulls-only?)]))

(define (%need-clone who place)
  (or (%clone-of place)
      (error who (format "Tuna knows no clone of ~a/~a; clone it first" (caddr place) (cadddr place)))))

;; A checkout moves a clone's HEAD, so a clone the command was not given in is
;; named and agreed to first.
(define (%agreed-clone place number)
  (or (%given-clone place)
      (let ([clones (%clones place)]
            [folder (lambda (r) (%without-slash (git:repository-root r)))])
        (if (null? (cdr clones))
            (and (ask:y-or-n? (format "Check out #~a in ~a?" number (folder (car clones)))) (car clones))
            (ask:choice (format "Check out #~a in: " number) (map (lambda (r) (cons (folder r) r)) clones))))))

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

(define (%show-diff! place number git-repository value)
  (let* ([given (and (%given-clone place) #t)]
         [b (%diff-buffer git-repository value)])
    (%set-local! b %diffed (list place number) %opened-from-clone? given)
    (%show! b)
    (%mark-read! place number (%head-of value))
    b))

(define (%address value)
  (git-forge/model:topic-url value))

(define (%address-at-point)
  (let* ([v (views:current)] [b (and v (views:buffer v))])
    (let-values ([(start end) (if b (browse-url:url-at b (views:point v)) (values #f #f))])
      (cond
        [start (document:text (buffers:document b) start end)]
        [(%section-of '(forge-check))
         => (lambda (s)
              (or (%attribute s 'url) (error 'git-forge:browse-topic "This check has no web page")))]
        [(and (%page-of b) (%section-of '(commit)))
         => (lambda (s)
              (let ([place (car (%page-of b))])
                (format "https://~a/~a/~a/commit/~a" (cadr place) (caddr place) (cadddr place) (ui:section-value s))))]
        [else
         (let-values ([(place number) (apply values (%target #f))])
           (cond
             [(%section-of '(forge-topic forge-page)) => ui:section-value]
             [else (%address (%whole-topic place number))]))]))))

;;; What you have read of a pull request

(define (%head-of value)
  (let ([pull (and value (git-forge/model:topic-pull value))])
    (and pull (git-forge/model:pull-head-commit pull))))

(define (%saved-value request)
  (let-values ([(value age) (saved request)])
    value))

(define (%mark-read! place number head)
  (when head
    (guard (c [(git-forge/failure:failure? c) (report c)])
      (git-forge/drafts:set-read-head! place number head))))

(define (%read-head place number)
  (guard (c [(git-forge/failure:failure? c) (report c) #f])
    (git-forge/drafts:read-head place number)))

;; What opening a page or asking for it shows is read; what a refresh of
;; Tuna's own brings is not, nor what comes once the page is out of sight.
(define (%read-page! place number)
  (let ([request (%page-request (list place number))])
    (%mark-read! place number (%head-of (%saved-value request)))
    (let ([task (%refresh! request)])
      (call-as-owner %self
        (lambda ()
          (spawn-task
            (lambda (restore)
              ;; The refreshed hook has said why it failed.
              (guard (c [(git-forge/failure:failure? c) (void)])
                (let ([value (%await task request)])
                  (when (exists (lambda (b) (and (equal? (%page-of b) (list place number)) (pair? (views:showing b))))
                          (buffers:all))
                    (%mark-read! place number (%head-of value))))))))))))

;;; Messages to a forge

(options:define-option %message #f (lambda (v) (or (not v) (list? v)))
  "The place, number and kind of the message a buffer holds, set locally.")

(tables:define-table message-keymap "Keys in a buffer where you write a message to a forge.")

(hooks:define-hook message-mode-hook "Called in each buffer where you write a message to a forge, as it is made.")

(hooks:define-hook sent
  "Called with a topic and what was done to it, approve, request-changes, review or comment, after the forge confirms it.")

(modes:define-minor-mode message-mode
  "Whether the buffer holds a message to a forge: C-c C-c sends it and C-c C-k throws it away."
  (keymap message-keymap))

(define (%message-key place number kind) (format "~s" (list place number kind)))

;; While a message is sent or looked for, its kind of work and the task.
(define %under-way (make-hashtable string-hash string=?))

;; The draft last read or kept, for what is drawn, and why it is not saved.
(define %known-drafts (make-hashtable string-hash string=?))

(define %unsaved (make-hashtable string-hash string=?))

(define (%busy key)
  (let ([work (hashtable-ref %under-way key #f)])
    (and work (not (eq? (task-state (cdr work)) 'done)) (car work))))

(define (%draft-key draft)
  (%message-key (git-forge/drafts:draft-place draft) (git-forge/drafts:draft-number draft)
    (git-forge/drafts:draft-kind draft)))

(define (%blank? text)
  (for-all char-whitespace? (string->list text)))

(define (%load-draft place number kind)
  (let ([draft (git-forge/drafts:load place number kind)])
    (when draft (hashtable-set! %known-drafts (%draft-key draft) draft))
    draft))

(define (%keep! draft)
  (let ([key (%draft-key draft)])
    (hashtable-set! %known-drafts key draft)
    (git-forge/drafts:save! draft)
    (hashtable-delete! %unsaved key)))

(define (%drop! place number kind)
  (git-forge/drafts:delete! place number kind)
  (let ([key (%message-key place number kind)])
    (hashtable-delete! %known-drafts key)
    (hashtable-delete! %unsaved key)))

;; Keeps DRAFT, or remembers why it is not, which its buffer says.
(define (%try-keep! draft)
  (guard (c [(git-forge/failure:failure? c) (hashtable-set! %unsaved (%draft-key draft) (condition-message c))])
    (%keep! draft)))

(define (%try-load place number kind)
  (guard (c [(git-forge/failure:failure? c)
             (hashtable-set! %unsaved (%message-key place number kind) (condition-message c))
             (hashtable-ref %known-drafts (%message-key place number kind) #f)])
    (%load-draft place number kind)))

;; Whether DRAFT holds what you wrote, or a message that may have arrived.
(define (%waiting? draft)
  (and draft
       (or (git-forge/drafts:draft-attempt draft) (not (%blank? (git-forge/drafts:draft-body draft))))
       #t))

(define (%with-body draft body head)
  (git-forge/drafts:make-draft (git-forge/drafts:draft-place draft) (git-forge/drafts:draft-number draft)
    (git-forge/drafts:draft-kind draft) body (git-forge/drafts:draft-attempt draft)
    (git-forge/drafts:draft-note draft) head))

(define (%new-draft place number kind head)
  (git-forge/drafts:make-draft place number kind "" #f #f head))

(define (%noun kind)
  (case kind
    [(approve) "approval"]
    [(request-changes) "request for changes"]
    [(review) "review"]
    [(comment) "comment"]))

(define (%done kind number)
  (format (case kind
            [(approve) "Approved #~a"]
            [(request-changes) "Requested changes on #~a"]
            [(review) "Sent your review of #~a"]
            [(comment) "Commented on #~a"])
    number))

(define (%forge-name value)
  (git-forge/backend:backend-name
    (git-forge/backend:backend-for (git-forge/model:repository-kind (git-forge/model:topic-repository value)))))

;; The row of a list that names the topic NUMBER at PLACE.
(define (%saved-row place number)
  (let* ([repository (git-forge/rows:place->repository place)]
         [full (git-forge/model:repository-full-name repository)])
    (exists (lambda (request)
              (let ([listing (%saved-value request)])
                (and listing
                     (find (lambda (t)
                             (and (= number (git-forge/model:topic-number t))
                                  (string-ci=? full (git-forge/model:repository-full-name
                                                      (git-forge/model:topic-repository t)))))
                       (git-forge/model:listing-topics listing)))))
      (cons* (pulls repository) (issues repository) (dashboard (git-forge/model:repository-host repository))))))

;; The newest saved copy of the topic, or #f.
(define (%saved-topic place number)
  (let ([whole (%saved-value (%page-request (list place number)))]
        [row (%saved-row place number)])
    (if (and whole row)
        (if (> (git-forge/model:topic-updated row) (git-forge/model:topic-updated whole)) row whole)
        (or whole row))))

(define (%known-topic place number)
  (or (%saved-topic place number) (%whole-topic place number)))

;; The head a verdict names when none was read: the row's, else the page's.
(define (%shown-head place number value)
  (%head-of (or (%saved-row place number) value)))

(define (%message-of b)
  (and b (buffers:live? b) (buffers:with-buffer b (%message))))

(define (%message-buffer place number kind)
  (find (lambda (b) (equal? (%message-of b) (list place number kind))) (buffers:all)))

(define (%text b)
  (let ([doc (buffers:document b)])
    (document:text doc 1 (fx- (document:length doc) 1))))

(define (%set-text! b text)
  (buffers:replace! b 1 (fx- (document:length (buffers:document b)) 1) text))

(define (%make-message-buffer place number kind body)
  (let ([b (buffers:make (buffers:free-name (format "~a ~a/~a#~a" (git-forge/answer:kind-title kind)
                                              (caddr place) (cadddr place) number))
             body)])
    (modes:set-major-mode markdown:mode b)
    (%set-local! b message-mode #t %message (list place number kind) files:offer-save? #f views:wrap-lines #t)
    (when (%busy (%message-key place number kind))
      (buffers:set-read-only! b #t))
    (buffers:with-buffer b (message-mode-hook))
    b))

(define (%redraw-page! place number)
  (for-each (lambda (b) (when (equal? (%page-of b) (list place number)) (%draw-page! b)))
    (buffers:all)))

(define (%save-message! b)
  (let ([message (%message-of b)])
    (when message
      (let*-values ([(place number kind) (apply values message)])
        (let ([text (%text b)]
              [key (%message-key place number kind)])
          ;; While it is sent the text cannot change, and the draft is the
          ;; sending task's.
          (unless (%busy key)
            (let ([draft (or (%try-load place number kind)
                             (%new-draft place number kind (%head-of (%saved-topic place number))))])
              (unless (and (string=? text (git-forge/drafts:draft-body draft)) (not (hashtable-ref %unsaved key #f)))
                (%try-keep! (%with-body draft text (git-forge/drafts:draft-head draft)))
                (%redraw-page! place number)))))))))

(define %save-due (make-weak-eq-hashtable))

(define (%message-edited b edit)
  (when (and (%message-of b) (not (eq-hashtable-ref %save-due b #f)))
    (eq-hashtable-set! %save-due b #t)
    (call-as-owner %self
      (lambda ()
        (timers:run-after 1
          (lambda ()
            (eq-hashtable-delete! %save-due b)
            (%save-message! b)))))))

(define (%save-messages!)
  (for-each %save-message! (buffers:all)))

;; Whether B holds words that cannot be kept, after trying again.
(define (%unkept? b)
  (and (%message-of b)
       (begin
         (%save-message! b)
         (hashtable-ref %unsaved (apply %message-key (%message-of b)) #f))
       (not (%blank? (%text b)))))

(define (%may-close? b)
  (or (not (commands:this-command))
      (not (%unkept? b))
      (ask:yes-or-no? (format "~a cannot be saved; close it and lose its text? " (buffers:name b)))))

(define (%unkept-question verb)
  (and (exists %unkept? (buffers:all))
       (format "A message to a forge cannot be saved; ~a and lose its text? " verb)))

;; The view each message was opened from, which closing it selects again, as
;; Emacs's quit-window does.
(define %opened-from (make-weak-eq-hashtable))

(define (%close-message! place number kind)
  (let ([b (%message-buffer place number kind)])
    (when b
      ;; Else the text would be saved again as the buffer is killed.
      (%set-local! b %message #f)
      (when (eq? b (views:buffer (layout:selected-view)))
        (let ([from (eq-hashtable-ref %opened-from b #f)])
          (layout:quit-view)
          (when (memq from (layout:views))
            (layout:select! from))))
      (buffers:kill! b))))

(define (%point-at-end! b)
  (let ([end (fx- (document:length (buffers:document b)) 1)])
    (for-each (lambda (v) (views:set-point! v end)) (views:showing b))))

(define (%open-message! place number kind quote)
  (let* ([value (%known-topic place number)]
         [key (%message-key place number kind)]
         [draft (%try-load place number kind)]
         [made (%message-buffer place number kind)]
         [reason (git-forge/answer:refusal value kind (%forge-name value))])
    (when (and reason (not made) (not (%waiting? draft)))
      (error (%command-name kind) (format "Cannot ~a: ~a" (%verb kind) reason)))
    (let ([b (or made (%make-message-buffer place number kind
                        (if draft (git-forge/drafts:draft-body draft) "")))])
      (unless (%busy key)
        (when quote
          (%set-text! b (git-forge/answer:with-quote (%text b) quote)))
        (%try-keep! (%with-body (or draft (%new-draft place number kind #f)) (%text b)
                      ;; The commit it was begun against, not the newest the list has.
                      (or (and (%waiting? draft) (git-forge/drafts:draft-head draft))
                          (%shown-head place number value)))))
      (let ([from (layout:selected-view)]
            [view (layout:display-buffer b)])
        (unless (eq? from view)
          (eq-hashtable-set! %opened-from b from))
        (layout:select! view))
      (when (or quote (not made))
        (%point-at-end! b))
      (%redraw-page! place number)
      (when (and draft (git-forge/drafts:draft-attempt draft) (not (%busy key)))
        (let ([draft (%with-body draft (%text b) (git-forge/drafts:draft-head draft))])
          (%deliver! draft (%commit-of draft) #f))))))

(define (%command-name kind)
  (case kind
    [(approve) 'git-forge:approve]
    [(request-changes) 'git-forge:request-changes]
    [(review) 'git-forge:review-comment]
    [(comment) 'git-forge:comment]))

(define (%verb kind)
  (case kind
    [(approve) "approve"]
    [(request-changes) "request changes"]
    [(review) "review"]
    [(comment) "comment"]))

;; The commits between the one you read and the head, shown when an approval
;; asks about them.
(define (%show-new-commits! place number read standing)
  (let ([git-repository (%clone-of place)]
        [topic (git-forge/model:standing-topic standing)]
        [head (git-forge/model:standing-head standing)])
    (cond
      [(not git-repository)
       (format "Tuna knows no clone of ~a/~a; clone it to see them" (caddr place) (cadddr place))]
      [else
       (diff-range git-repository topic)
       (unless (git:resolve-commit git-repository read)
         (git:run git-repository
           (list "fetch" "--no-tags" (%remote-of 'git-forge:approve git-repository topic) read)))
       (let ([b (git-diff:show-locked git-repository (git-diff:range-spec (string-append read ".." head))
                  (git:diff-arguments))]
             [name (format "*git-diff: ~a #~a since you read it*" (git:repository-name git-repository) number)])
         (unless (buffers:find name)
           (buffers:rename! b name))
         (%set-local! b %diffed (list place number))
         (layout:select! (layout:display-buffer b))
         "N d shows the whole diff; after it, N a approves the new head")])))

;; Asked as an approval is about to go, when the head is not the commit it
;; names: #t to send it all the same, else what to keep the draft with.
(define (%approve-moved place number read standing)
  (let* ([since (git-forge/model:standing-since-read standing)]
         [when-read (if (equal? read (%read-head place number)) "you read it" "Tuna listed it")]
         [words (cond
                  [(not since) (string-append "The branch was rewritten since " when-read)]
                  [(eqv? since 1) (string-append "1 commit since " when-read)]
                  [else (format "~a commits since ~a" since when-read)])])
    (case (ask:multiple-choice (string-append words ": ")
            (list (ask:option "d" "see their diff" 'diff) (ask:option "a" "approve anyway" 'approve)
                  (ask:option "s" "stop" 'stop)))
      [(approve) #t]
      [(diff)
       (string-append words ". "
         (guard (c [(git-forge/failure:failure? c) (condition-message c)]
                   [(git:failed-condition? c) "Git could not fetch them"])
           (%show-new-commits! place number read standing)))]
      [else (string-append words "; nothing was sent")])))

;; A row of a saved list takes what the fetched topic says of it, so it shows
;; a verdict without the list being asked again.
(define (%with-topic-row document node)
  (let ([rows (%member document "nodes")]
        [url (%member node "url")])
    (and rows
         (exists (lambda (row) (equal? url (%member row "url"))) (vector->list rows))
         (map (lambda (entry)
                (if (string=? (car entry) "nodes")
                    (cons "nodes"
                      (vector-map
                        (lambda (row)
                          (if (equal? url (%member row "url"))
                              (map (lambda (field) (or (assoc (car field) node) field)) row)
                              row))
                        rows))
                    entry))
           document))))

(define (%fetch-again! place number)
  (let ([request (%page-request (list place number))])
    ;; A request made before the send would not have what was sent.
    (let ([earlier (hashtable-ref %in-flight (request-key request) #f)])
      (when earlier (join-task earlier)))
    (guard (c [(git-forge/failure:failure? c) (void)])
      (refresh request)
      (let-values ([(document fetched) (%load request)])
        (let ([node (and document (%member document "topic"))])
          (when node
            (git-forge/store:rewrite! (git-forge/model:host-name (%request-host request))
              (lambda (saved) (%with-topic-row saved node)))
            (%redraw! (lambda (keys) #t))))))))

;; The commit a verdict names, or #f for a comment.
(define (%commit-of draft)
  (and (not (eq? (git-forge/drafts:draft-kind draft) 'comment))
       (or (%read-head (git-forge/drafts:draft-place draft) (git-forge/drafts:draft-number draft))
           (git-forge/drafts:draft-head draft))))

;; Sends DRAFT, or with POST? #f looks for what it sent, in a task of the
;; plugin's own, which a quit of the command that began it does not stop.
(define (%deliver! draft commit post?)
  (let* ([place (git-forge/drafts:draft-place draft)]
         [number (git-forge/drafts:draft-number draft)]
         [kind (git-forge/drafts:draft-kind draft)]
         [key (%draft-key draft)]
         [b (%message-buffer place number kind)])
    (define (release!)
      (hashtable-delete! %under-way key)
      (let ([b (%message-buffer place number kind)])
        (when b (buffers:set-read-only! b #f))))
    (when b (buffers:set-read-only! b #t))
    (hashtable-set! %under-way key
      (cons (if post? 'sending 'looking)
            (call-as-owner %self
              (lambda ()
                (spawn-task
                  (lambda (restore)
                    (guard (c [#t (release!) (%redraw-page! place number) (raise c)])
                      (let-values ([(outcome kept standing) (%delivery draft commit post?)])
                        (release!)
                        (%delivered! place number kind outcome kept standing)))))))))
    (%redraw-page! place number)))

(define (%delivery draft commit post?)
  (let* ([place (git-forge/drafts:draft-place draft)]
         [number (git-forge/drafts:draft-number draft)]
         [kind (git-forge/drafts:draft-kind draft)]
         [host (git-forge/model:repository-host (git-forge/rows:place->repository place))]
         [seen #f])
    (define (look since)
      (%ask-forge host
        (lambda (backend credential address name)
          (let ([standing ((git-forge/backend:able backend (git-forge/backend:backend-look backend) "write")
                            credential address name (list 'topic (caddr place) (cadddr place) number)
                            (not (eq? kind 'comment)) (and (eq? kind 'approve) commit) since)])
            (set! seen standing)
            standing))))
    (define (send standing body commit)
      (%ask-forge host
        (lambda (backend credential address name)
          ((git-forge/backend:able backend (git-forge/backend:backend-send backend) "write")
            credential address name standing kind body commit))))
    (let-values ([(outcome kept)
                  (git-forge/deliver:deliver draft
                    (git-forge/backend:backend-name
                      (git-forge/backend:backend-for (git-forge/model:host-kind host)))
                    commit post? look send %keep! (lambda () (%drop! place number kind))
                    (lambda (standing) (%approve-moved place number commit standing)))])
      (values outcome kept seen))))

(define (%delivered! place number kind outcome kept standing)
  (let ([key (%message-key place number kind)])
    (when kept (hashtable-set! %known-drafts key kept))
    (cond
      [(eq? outcome 'arrived)
       (if kept
           (ask:message (git-forge/drafts:draft-note kept))
           (begin
             (%close-message! place number kind)
             (ask:message (%done kind number))))
       (%redraw-page! place number)
       (sent (git-forge/model:standing-topic standing) kind)
       (%fetch-again! place number)]
      [else
       (let ([note (git-forge/drafts:draft-note kept)])
         (when note (ask:message note))
         (unless (%message-buffer place number kind)
           (cond
             [(git-forge/drafts:draft-attempt kept)
              (layout:display-buffer (%make-message-buffer place number kind (git-forge/drafts:draft-body kept)))]
             ;; Of an approval that was not sent there is nothing to keep.
             [(%blank? (git-forge/drafts:draft-body kept))
              (guard (c [(git-forge/failure:failure? c) (report c)])
                (%drop! place number kind))]))
         (%redraw-page! place number))])))

;;; What a page says of answering

(define (%answer-kinds value)
  (if (git-forge/model:topic-pull value) '(approve request-changes review comment) '(comment)))

(define (%button-label kind)
  (case kind
    [(approve) "Approve"]
    [(request-changes) "Request changes"]
    [(review) "Review"]
    [(comment) "Comment"]))

(define (%joined-words words)
  (let loop ([words words] [text ""])
    (cond
      [(null? words) text]
      [(string=? text "") (loop (cdr words) (car words))]
      [else (loop (cdr words)
              (string-append text (if (null? (cdr words)) " and " ", ") (string-downcase (car words))))])))

(define (%action-lines value place number)
  (let* ([forge (%forge-name value)]
         [refusals (map (lambda (kind) (cons kind (git-forge/answer:refusal value kind forge))) (%answer-kinds value))])
    (cons
      (apply git-forge/rows:line
        (%spaced
          (map (lambda (refusal)
                 (%answer-button
                   `((kind . ,(car refusal)) (forge . ,place) (number . ,number)
                     ,@(if (cdr refusal) '((disabled . #t)) '()))
                   (%button-label (car refusal))))
            refusals)))
      (let loop ([rest (filter cdr refusals)])
        (if (null? rest)
            '()
            (let-values ([(same others) (partition (lambda (r) (string=? (cdr r) (cdar rest))) rest)])
              (cons (git-forge/rows:line
                      (git-forge/rows:shadow (%joined-words (map (lambda (r) (%button-label (car r))) same))
                        ": " (cdar rest)))
                    (loop others))))))))

(define (%spaced parts)
  (if (null? parts)
      '()
      (cons (car parts) (apply append (map (lambda (part) (list " " part)) (cdr parts))))))

(define (%first-line text)
  (let loop ([i 0] [start 0])
    (cond
      [(or (fx= i (string-length text)) (char=? (string-ref text i) #\newline))
       (let ([line (substring text start i)])
         (if (and (%blank? line) (fx< i (string-length text)))
             (loop (fx+ i 1) (fx+ i 1))
             (%cut line 60)))]
      [else (loop (fx+ i 1) start)])))

(define (%draft-line draft)
  (let* ([kind (git-forge/drafts:draft-kind draft)]
         [body (git-forge/drafts:draft-body draft)])
    (git-forge/rows:line
      (git-mode:face-span faces:warning
        (string-append "Your " (%noun kind)
          (cond
            [(eq? (%busy (%draft-key draft)) 'sending) " is being sent"]
            [(git-forge/drafts:draft-attempt draft) " may not have arrived"]
            [else " is not sent"])))
      (if (%blank? body) "" (string-append ": " (%first-line body)))
      "  "
      (%draft-link `((kind . ,kind) (forge . ,(git-forge/drafts:draft-place draft))
                     (number . ,(git-forge/drafts:draft-number draft)))
        "Open"))))

(define (%answer-lines value place number)
  (let ([drafts (guard (c [(git-forge/failure:failure? c)
                           (list (git-forge/rows:line (git-mode:face-span faces:warning (condition-message c))))])
                  (map %draft-line (filter %waiting? (git-forge/drafts:of place number))))]
        [actions (if value (%action-lines value place number) '())])
    (append actions drafts (if (and (null? actions) (null? drafts)) '() (list (git-forge/rows:line ""))))))

;;; The line above a message

(define (%message-target)
  (let ([e (keys:command-event)])
    (or (and (keys:event? e)
             (let* ([node (views:posn-node (keys:event-end e))]
                    [v (and node (layout:part-view node))])
               (and v (begin (layout:select! v) (views:buffer v)))))
        (buffers:current))))

(tables:define-table %send-keys "The keys of the button that sends a message.")

(tables:define-table %discard-keys "The keys of the button that throws a message away.")

(define (%button keys label)
  (haml (:button.ui-button.git-forge-message-button ([type "button"] [tabindex "-1"] [data-tuna-at (views:keymap-mark keys)])
          label)))

(define (%sentence words)
  (let ([n (string-length words)])
    (if (and (fx> n 0) (char=? #\. (string-ref words (fx- n 1))))
        (string-append words " ")
        (string-append words ". "))))

(define (%show-message-line view)
  (let ([message (%message-of (views:buffer view))])
    (and message
         (let*-values ([(place number kind) (apply values message)])
           (let* ([key (%message-key place number kind)]
                  [draft (hashtable-ref %known-drafts key #f)]
                  [busy (%busy key)]
                  [unsaved (hashtable-ref %unsaved key #f)]
                  [note (and draft (git-forge/drafts:draft-note draft))])
             (haml
               (:div.git-forge-message-line
                 (:span.git-forge-message-state ([role "status"])
                   (when unsaved
                     (:span ([data-face (symbol->string faces:warning)]) "Not saved: " (%sentence unsaved)))
                   (cond
                     [(eq? busy 'sending) "Sending…"]
                     [(eq? busy 'looking) "Looking for it on the forge…"]
                     [else
                      (list
                        (if note (haml (:span ([data-face (symbol->string faces:warning)]) (%sentence note))) '())
                        (format "C-c C-c ~a, C-c C-k throws it away"
                          (case kind
                            [(approve) "approves"]
                            [(request-changes) "requests changes"]
                            [(review) "sends your review"]
                            [(comment) "comments"])))]))
                 (unless busy
                   (:span.git-forge-message-buttons
                     (%button %send-keys (if (eq? kind 'review) "Send review" (%button-label kind)))
                     (%button %discard-keys "Throw away"))))))))))

(ui:define-segment message-line (show %show-message-line))

;;; Commands

(commands:define-command (visit-topic)
  "Shows the page of the pull request or issue at point, else of the page or the current branch, else of the one asked for."
  (let-values ([(place number) (apply values (%target #f))])
    (%open-page! place number)))

(commands:define-command (diff-pull)
  "Shows the diff of the pull request at point, else of the page's or the current branch's, else of the one asked for."
  (let-values ([(place number) (apply values (%target #t))])
    (let ([git-repository (or (%given-clone place) (%need-clone 'git-forge:diff-pull place))])
      (%show-diff! place number git-repository (%pull-topic 'git-forge:diff-pull place number)))))

;; A checkout moves a branch off a commit it held only where the author
;; rewrote the pull request.
(define (%checked-out! git-repository value check-out)
  (let* ([ref (string-append "refs/heads/" (git-forge/checkout:branch-for git-repository value (%head-ref value)))]
         [old (git:resolve-commit git-repository ref)])
    (let-values ([(branch folder) (check-out)])
      (ask:message
        (format "Checked out #~a as ~a in ~a~a" (git-forge/model:topic-number value) branch folder
          (if (and old (not (git:merged? git-repository old (string-append "refs/heads/" branch))))
              "; its author had rewritten it"
              "")))
      (values branch folder))))

(commands:define-command (checkout-pull)
  "Checks out the pull request at point, else the page's or the current branch's, else the one asked for, asking first in a clone the command was not given in."
  (let-values ([(place number) (apply values (%target #t))])
    (%need-clone 'git-forge:checkout-pull place)
    (let* ([value (%pull-topic 'git-forge:checkout-pull place number)]
           [git-repository (%agreed-clone place number)])
      (when git-repository
        (%checked-out! git-repository value (lambda () (checkout git-repository value)))
        (git-mode:refresh-repository git-repository)))))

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
  (let-values ([(place number) (apply values (%target #t))])
    (%need-clone 'git-forge:checkout-pull-in-worktree place)
    (let* ([value (%pull-topic 'git-forge:checkout-pull-in-worktree place number)]
           [git-repository (%agreed-clone place number)])
      (when git-repository
        (let ([folder (%read-worktree-folder git-repository number
                        (git-forge/checkout:branch-for git-repository value (%head-ref value)))])
          (let-values ([(branch where)
                        (%checked-out! git-repository value
                          (lambda () (checkout-in-worktree git-repository value folder)))])
            (git-mode:refresh-repository git-repository)
            (git-status:show-in-selected-view (git:find-repository where))))))))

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
      [(%page-of b) => (lambda (page) (%read-page! (car page) (cadr page)))]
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
               [git-repository (or (%given-clone place) (%need-clone 'git-forge:visit-thread place))]
               [b (%show-diff! place number git-repository (%pull-topic 'git-forge:visit-thread place number))])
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
    (%open-page! place (document:node-attribute link 'number))))

(ui:define-link %reference-link open-reference)

(define (%who-target pulls-only? proc)
  (let-values ([(place number) (apply values (%target pulls-only?))])
    (proc place number)))

(define (%approve! place number)
  (let* ([value (%known-topic place number)]
         [key (%message-key place number 'approve)])
    (cond
      [(%busy key) (ask:message "It is being sent")]
      ;; A message begun is this same act: sending without it would lose it.
      [(%waiting? (%try-load place number 'approve)) (%open-message! place number 'approve #f)]
      [else
       (let ([reason (git-forge/answer:refusal value 'approve (%forge-name value))])
         (when reason
           (error 'git-forge:approve (format "Cannot approve #~a: ~a" number reason))))
       ;; Taken before the question: a refresh may bring another while it stands.
       (let* ([read (%read-head place number)]
              [commit (or read (%shown-head place number value))])
         (case (ask:multiple-choice
                 (format "Approve #~a ~a~a? " number (%cut (git-forge/model:topic-title value) 50)
                   (if read "" ", which you have not opened"))
                 (list (ask:option "y" "yes" 'yes) (ask:option "n" "no" 'no) (ask:option "m" "add a message" 'message)))
           [(yes)
            (ask:message (format "Approving #~a…" number))
            (%deliver! (%new-draft place number 'approve commit) commit #t)]
           [(message) (%open-message! place number 'approve #f)]
           [else (void)]))])))

(define (%answer! kind place number)
  (if (eq? kind 'approve)
      (%approve! place number)
      (%open-message! place number kind #f)))

(commands:define-command (approve)
  "Approves the pull request at point, else the page's or the current branch's, after asking; m at the question writes a message first."
  (%who-target #t %approve!))

(commands:define-command (request-changes)
  "Opens the message that requests changes of the pull request at point, else of the page's or the current branch's."
  (%who-target #t (lambda (place number) (%open-message! place number 'request-changes #f))))

(commands:define-command (review-comment)
  "Opens the message of a review with a comment only of the pull request at point, else of the page's or the current branch's."
  (%who-target #t (lambda (place number) (%open-message! place number 'review #f))))

;; The region's text, or with a prefix the whole comment at point.
(define (%quoted prefix)
  (let* ([v (views:current)]
         [region (and v (not (%message-of (views:buffer v))) (views:region-bounds v))])
    (cond
      [(pair? region)
       (views:set-mark! v #f)
       (document:text (buffers:document (views:buffer v)) (car (car region)) (cdr (car region)))]
      [prefix
       (let* ([section (%section-of '(forge-entry forge-comment forge-description))]
              [body (and section (%attribute section 'body))])
         (unless (and body (not (%blank? body)))
           (error 'git-forge:comment "No comment at point"))
         body)]
      [else #f])))

(commands:define-command (comment [prefix (commands:prefix-argument)])
  "Opens the message that comments on the pull request or issue at point, else the page's or the current branch's; the region's text, or with a prefix the comment at point, starts it quoted."
  (when (%section-of '(forge-thread))
    (error 'git-forge:comment "Tuna cannot reply to a thread yet; N o opens the web page"))
  (let ([quoted (%quoted prefix)])
    (%who-target #f (lambda (place number) (%open-message! place number 'comment quoted)))))

(commands:define-command (send-message)
  "Sends the message the buffer holds; while it is being sent, does nothing."
  (let* ([b (%message-target)]
         [message (%message-of b)])
    (unless message
      (error 'git-forge:send-message "No message to a forge here"))
    (let*-values ([(place number kind) (apply values message)])
      (unless (%busy (%message-key place number kind))
        (let ([text (%text b)])
          (if (and (not (eq? kind 'approve)) (%blank? text))
              (ask:message "An empty message is not sent")
              (let ([draft (or (%try-load place number kind)
                               (%new-draft place number kind (%head-of (%saved-topic place number))))])
                (%deliver! (%with-body draft text (git-forge/drafts:draft-head draft)) (%commit-of draft) #t))))))))

(commands:define-command (discard-message)
  "Throws away the message the buffer holds, asking first when it holds text."
  (let* ([b (%message-target)]
         [message (%message-of b)])
    (unless message
      (error 'git-forge:discard-message "No message to a forge here"))
    (let*-values ([(place number kind) (apply values message)])
      (let ([draft (%try-load place number kind)])
        (cond
          [(%busy (%message-key place number kind)) (ask:message "It is being sent")]
          [(or (and (%blank? (%text b)) (not (and draft (git-forge/drafts:draft-attempt draft))))
               (ask:y-or-n?
                 (format "Throw away this ~a~a? " (%noun kind)
                   (if (and draft (git-forge/drafts:draft-attempt draft)) ", which may have arrived" ""))))
           (%drop! place number kind)
           (%close-message! place number kind)
           (%redraw-page! place number)])))))

(define (%pushed-topic)
  (let ([button (ui:pushed-button)])
    (values (document:node-attribute button 'kind) (document:node-attribute button 'forge)
      (document:node-attribute button 'number))))

(commands:define-command (%answer-pushed)
  "Does what the button of a page says."
  (let-values ([(kind place number) (%pushed-topic)])
    (%answer! kind place number)))

(commands:define-command (%open-draft-pushed)
  "Opens the draft the page's line names."
  (let-values ([(kind place number) (%pushed-topic)])
    (%open-message! place number kind #f)))

(ui:define-button %answer-button %answer-pushed)

(ui:define-link %draft-link %open-draft-pushed)

(define (%target-if-any)
  (cond
    [(%section-of '(forge-topic)) => (lambda (s) (list (%attribute s 'forge) (%attribute s 'number)))]
    [(%page-of (buffers:current))]
    [(buffers:with-buffer (buffers:current) (%diffed))]
    [else #f]))

;; Why the menu's entry for KIND is dim, as far as the saved copy knows.
(define (%inapt kind)
  (let* ([target (%target-if-any)]
         [value (and target (%saved-topic (car target) (cadr target)))])
    (and value (git-forge/answer:refusal value kind (%forge-name value)))))

(transient:define-menu review-menu "Reviewing a pull request." (title "Review"))

(commands:define-command (show-review-menu)
  "Shows the menu of the reviews that ask for a message."
  (transient:show! review-menu))

(transient:define-menu menu "The pull requests and issues of a forge." (title "Forge"))

(commands:define-command (show-menu)
  "Shows the menu of pull requests and issues."
  (transient:show! menu))

(transient:add! review-menu #f
  (transient:inapt-if (lambda () (%inapt 'request-changes)) (transient:command "r" "Request changes" request-changes))
  (transient:inapt-if (lambda () (%inapt 'review)) (transient:command "c" "Comment only" review-comment)))
(transient:add! menu "Pull request or issue"
  (transient:command "v" "Visit page" visit-topic)
  (transient:command "d" "Diff" diff-pull)
  (transient:command "c" "Check out" checkout-pull)
  (transient:command "w" "Check out in new worktree" checkout-pull-in-worktree)
  (transient:command "o" "Open web page" browse-topic)
  (transient:command "y" "Copy address" copy-address))
(transient:add! menu "Answer"
  (transient:inapt-if (lambda () (%inapt 'approve)) (transient:command "a" "Approve" approve))
  (transient:command "r" "Review…" show-review-menu)
  (transient:inapt-if (lambda () (%inapt 'comment)) (transient:command "R" "Comment" comment)))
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
(for-each
  (lambda (keys)
    (keys:bind! keys "R" comment)
    (keys:bind! keys "C-c C-n" comment))
  (list git-forge/rows:topic-section-keys page-keymap lists-keymap))
(keys:bind! message-keymap "C-c C-c" send-message)
(keys:bind! message-keymap "C-c C-k" discard-message)
(keys:bind! message-keymap "C-c C-n" comment)
(for-each
  (lambda (keys command)
    (keys:bind! keys "<mouse-1>" command)
    (keys:bind! keys "<down-mouse-1>" keys:ignore)
    (keys:bind! keys "<drag-mouse-1>" keys:ignore))
  (list %send-keys %discard-keys)
  (list send-message discard-message))
(tables:set! header-line:segments message-line (header-line:staying 10))
(hooks:add! buffers:after-edit %message-edited)
(hooks:add! buffers:killed %save-message!)
(hooks:add! buffers:kill-queries %may-close?)
(hooks:add! ending:questions %unkept-question)

(tables:set! web:stylesheets 'git-forge "git-forge/git-forge.css")
(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list checkout-pull checkout-pull-in-worktree diff-pull show-lists visit-topic))
(for-each (lambda (command) (tables:set! commands:command-modes command (list git-mode:mode)))
  (list approve more-rows request-changes review-comment show-review-menu))
(for-each (lambda (command) (tables:set! commands:command-modes command (list page-mode)))
  (list visit-commit visit-thread))
(tables:set! commands:command-modes open-reference '())
(tables:set! git-mode:margins page-mode
  (git-mode:margin-settings (git-mode:margin-parts shown) (git-mode:margin-style age) 18))
(hooks:add! git-status:headers %pull-header 25)
(hooks:add! git-status:sections %forge-sections 100)
(hooks:add! git-log:hidden-refs (lambda (git-repository) '("refs/forge/*")))
(hooks:add! refreshed %redraw-on-answer)

(hooks:add! git-branches:refs-shown?
  (lambda (full-name) (not (%after-prefix full-name "refs/forge/"))))

(on-exit git-forge/store:close!)
(on-exit git-forge/drafts:close!)
;; Newest first, so the texts are saved before the file is closed.
(on-exit %save-messages!)
