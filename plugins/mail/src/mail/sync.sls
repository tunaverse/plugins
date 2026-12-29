#!tuna
(plugin (mail sync))
(import (mail store) (mail servers) (mail accounts) (mail sign-in) (mail drives) (mail cleanup) (only (mail html) clean-text) (processes) (timers) (options) (scopes) (hooks) (tables) (ask) (buffers) (document) (plugins))

(define %self (current-owner))

(define %timer #f)

;; A scope's local value of the interval starts no timer: the timer
;; follows the setting.
(define (%interval-changed value)
  (unless (scopes:current)
    (when %timer
      (timers:cancel! %timer)
      (set! %timer #f))
    (when value
      (set! %timer (call-as-owner %self (lambda () (timers:run-after 0 (lambda () (when (%any-account?) (%start! #t))) value)))))))

(define (%any-account?) (pair? (tables:entries mail/store:accounts)))

;; -V names each channel above its errors, which name no account.
(options:define-option command '("mbsync" "-V" "--all") (lambda (v) (or (not v) (processes:command-line? v)))
  "The sync program and its arguments, run with no shell, or #f for a run that only indexes.")

(options:define-option interval 300 (lambda (v) (or (not v) (and (real? v) (positive? v) (not (infinite? v)))))
  "Seconds between syncs while Tuna runs and there is an account, or #f for none; setting a number starts a sync at once."
  %interval-changed)

(hooks:define-hook finished "Called with a sync's result once its index has ended.")

(define-record-type (%result %make-result result?)
  (sealed #t)
  (fields status added message ended))

(define (%check-result who v) (unless (result? v) (assertion-violation who "not a sync result" v)))

(define (result-status r) (%check-result 'mail/sync:result-status r) (%result-status r))
(define (result-added r) (%check-result 'mail/sync:result-added r) (%result-added r))
(define (result-message r) (%check-result 'mail/sync:result-message r) (%result-message r))
(define (result-ended r) (%check-result 'mail/sync:result-ended r) (%result-ended r))

(define %running #f)
(define %runner #f)
(define %process #f)
(define %indexing #f)
(define %stopped #f)
(define %last #f)
(define %error-line #f)
(define %locked #f)
(define %minutes 0)
(define %minute-timer #f)
(define %said-failure #f)
(define %for-change? #f)
(define %no-room #f)

;;; The accounts added on the screen

(hooks:define-hook account-changed "Called with no arguments when the stage, the last fetch or the failure of an account added on the screen has changed. An entry must not pause.")

(hooks:define-hook inbox-here "Called with the accounts added on the screen whose inboxes were fetched for the first time and are indexed.")

(define-record-type (%state %make-state account-state?)
  (sealed #t)
  (fields (mutable stage) (mutable fetched) (mutable failure) (mutable held?))
  (protocol (lambda (new) (lambda () (new #f #f #f #f)))))

(define-record-type (%failure %make-failure failure?)
  (sealed #t)
  (fields password? text time))

(define %states (make-hashtable string-hash string=?))

(define (%state-of a) (%state-at (mail/accounts:address a)))

(define (%state-at address)
  (or (hashtable-ref %states address #f)
      (let ([state (%make-state)]) (hashtable-set! %states address state) state)))

(define (account-stage a) (and (running?) (%state-stage (%state-of a))))
(define (account-fetched a) (%state-fetched (%state-of a)))
(define (account-failure a) (%state-failure (%state-of a)))
(define (account-held? a) (%state-held? (%state-of a)))

(define (%check-failure who v) (unless (failure? v) (assertion-violation who "not a failure" v)))
(define (failure-password? v) (%check-failure 'mail/sync:failure-password? v) (%failure-password? v))
(define (failure-text v) (%check-failure 'mail/sync:failure-text v) (%failure-text v))
(define (failure-time v) (%check-failure 'mail/sync:failure-time v) (%failure-time v))

(define (%now) (time-second (current-time)))

(define (%stage! a stage)
  (%state-stage-set! (%state-of a) stage)
  (account-changed))

;; Some providers lock an account after a number of refused passwords, so
;; one is not sent again unasked.
(define (%fail! a password? text)
  (when password? (%state-held?-set! (%state-of a) #t))
  (%state-failure-set! (%state-of a) (%make-failure password? (clean-text text) (%now)))
  (%stage! a #f))

(define (%note-fetched! a)
  (%state-failure-set! (%state-of a) #f)
  (%state-fetched-set! (%state-of a) (%now))
  (mail/accounts:note-fetched! a)
  (account-changed))

;; An account added again starts with nothing known of it.
(define (%forget-removed!)
  (let ([kept (map mail/accounts:address (mail/accounts:all))])
    (vector-for-each (lambda (address) (unless (member address kept) (hashtable-delete! %states address))) (hashtable-keys %states))))

;; A stop skips the handler that ends a run, so a run whose task has
;; ended is over.
(define (running?) (and %running (not (eq? (task-state %runner) 'done))))

(define (last-result) %last)

(define %log-name "*mail-sync*")

(define (%log-buffer)
  (or (buffers:find %log-name)
      (let ([b (buffers:make %log-name "")])
        (buffers:set-read-only! b #t)
        b)))

;; A text buffer's document is its root node, whose opening and closing
;; take a position each, so its text lies between them.
(define (%log-end b) (fx- (document:length (buffers:document b)) 1))

(define %log-limit-characters 1000000)

(define (%next-line b at)
  (let* ([text (buffers:text-between (buffers:document b) at (fxmin (%log-end b) (fx+ at 1000)))] [n (string-length text)])
    (let loop ([i 0])
      (cond [(fx= i n) at] [(char=? (string-ref text i) #\newline) (fx+ at i 1)] [else (loop (fx+ i 1))]))))

(define (%log! line)
  (let* ([b (%log-buffer)] [at (%log-end b)])
    (buffers:splice! b at at (document:from-datum (string-append line "\n")))
    (let ([extra (fx- (%log-end b) 1 %log-limit-characters)])
      (when (fx> extra 0)
        (buffers:splice! b 1 (%next-line b (fx+ extra 1)) (document:from-datum ""))))))

(define (%clear-log!) (let ([b (%log-buffer)]) (buffers:splice! b 1 (%log-end b) (document:from-datum ""))))

(define (%begin-log! line)
  (%clear-log!)
  (%log! (if line (%join line " ") "notmuch new")))

;; mbsync's errors go to standard error and the channels' names to
;; standard output. Read from two pipes, an error can land below the next
;; channel's name, so a run that names its channels is read from one, and
;; its errors are told from its progress, which starts in one of these
;; ways: the texts of info() and infon() in isync 1.4.4's and 1.5.1's source.
(define %progress-starts
  '("Reading configuration file " "Channel " "Channels: " "Starting " "Resolving " "Connecting to "
    "Connection is now encrypted" "Logging in..." "Authenticating with SASL mechanism " "NOT using available SASL mechanism"
    "Opening " "Creating " "Deleting " "Loading " "far side: " "near side: " "Synchronizing..." "Skipping due to "))

(define (%mbsync? line) (string=? (path-last (car line)) "mbsync"))

(define (%names-channels? line) (and (%mbsync? line) (member "-V" (cdr line)) #t))

(define (%progress? line) (exists (lambda (start) (%starts-with? line start)) %progress-starts))

;; Told in one line with the address it tries, when mbsync 1.5 writes both
;; at once.
(define %no-connection "Cannot connect to ")

;; A host has several addresses, and mbsync tells of each it cannot reach,
;; also when the next one answers: what went wrong after that is the reason.
(define (%only-an-address? line) (%starts-with? line %no-connection))

(define (%note-error! line)
  (cond
    [(and (%starts-with? line "Error: channel ") (%contains? line " is locked")) (set! %locked #t)]
    [(and %error-line (%only-an-address? %error-line) (not (%only-an-address? line)) (not (%starts-with? line "No working address found")))
     (set! %error-line line)]
    ;; isync writes its notices to standard error too, with no common
    ;; prefix for its warnings, so only a notice is passed over.
    [(or %error-line (string=? (%trim line) "") (%contains? (string-downcase line) "notice:")) (void)]
    [else (set! %error-line line)]))

;; What the server of the channel being fetched is told in secret.
(define %secrets '())

(define %refusal "returned an error: ")

;; What mbsync says before the server's own words tells a refused password
;; from another failure.
(define (%without-secrets line)
  (define (secret? text) (mail/sign-in:holds-secret? text %secrets))
  (cond
    [(not (secret? line)) line]
    [else
     (let ([mbsyncs (%through line %refusal)])
       (if (and mbsyncs (not (secret? mbsyncs))) mbsyncs "A line that held the password is left out"))]))

;; note! is given the line as it was written, and as it may be shown.
(define (%receiver note!)
  (processes:line-receiver
    (lambda (line end)
      (unless (eof-object? line)
        (let ([shown (%without-secrets line)])
          (%log! shown)
          (note! line shown))))))

(define (%say-running)
  (ask:message
    (cond
      [%indexing "Mail is indexing; it ends by itself"]
      [(fx= %minutes 0) "Mail is syncing; C-u G stops it"]
      [else (format "Mail has been syncing for ~a minute~a; C-u G stops it" %minutes (if (fx= %minutes 1) "" "s"))])))

(define (%count-minutes!)
  (set! %minute-timer
    (call-as-owner %self
      (lambda ()
        (timers:run-after 60
          (lambda ()
            (set! %minutes (fx+ %minutes 1))
            (when (fx= %minutes 60) (%say-running)))
          60)))))

;; The user's program fetches for the accounts of init.ss. With no account
;; at all it runs as it did for a user whose mail it fetches alone.
(define (%users-line) (and (or (pair? (mail/store:written-accounts)) (null? (mail/accounts:in-use))) (command)))

(define (%start! quiet?)
  (cond
    [(running?) (unless quiet? (%say-running))]
    [(mail/accounts:changing?) (unless quiet? (ask:message "Mail is fetched once the accounts are changed"))]
    [else
      (let ([line (%users-line)] [added? (pair? (mail/accounts:in-use))])
        (if (and added? (not line)) (%clear-log!) (%begin-log! line))
        (set! %indexing (not (or line added?)))
        (set! %stopped #f)
        (set! %for-change? #f)
        (set! %no-room #f)
        (set! %process #f)
        (set! %error-line #f)
        (set! %locked #f)
        (set! %minutes 0)
        (unless quiet? (ask:message "Syncing mail…"))
        (set! %runner (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%run! quiet? line))))))
        (set! %running #t))]))

;; The accounts of init.ss have their mail in the same folder.
(define (%folder-gone)
  (and (pair? (mail/accounts:in-use))
       (begin (mail/accounts:prepared!) (mail/accounts:missing-folder))))

(define (%start-program! line on-exit)
  (if (%names-channels? line)
      (processes:start (car line) (cdr line)
        (%receiver
          (lambda (line shown)
            (cond
              [(not (%progress? line)) (%note-error! shown)]
              [(and (%starts-with? line "Connecting to ") (%after shown %no-connection))
               => (lambda (rest) (%note-error! (string-append %no-connection rest)))])))
        on-exit (processes:options [query-on-exit #f]))
      (processes:start (car line) (cdr line) (%receiver (lambda (line shown) (void))) on-exit
        (processes:options [query-on-exit #f]) (%receiver (lambda (line shown) (%note-error! shown))))))

(define (%program-status line)
  (suspend
    (lambda (resume)
      (set! %process (%start-program! line (lambda (status) (resume (lambda () status)))))
      (processes:close-input! %process)
      (%count-minutes!))))

(define (%fetch! line)
  (if (processes:program-path (car line))
      (let ([status (%program-status line)])
        (set! %process #f)
        (timers:cancel! %minute-timer)
        (%log! (format "~a ~a" (car line) (if (condition? status) "could not start" (processes:status-text status))))
        (cond
          [(or %stopped (eqv? status 0)) #f]
          [(condition? status) (format "could not start ~a" (car line))]
          [%error-line => values]
          [%locked #f]
          [else (format "~a ~a" (car line) (processes:status-text status))]))
      (let ([failure (format "could not start ~a" (car line))])
        (%log! failure)
        failure)))

;; There may be no account yet, or no index.
(define (%inbox-unread)
  (guard (c [(error? c) #f])
    (mail/store:count (format "tag:unread and (~a)" (mail/store:role-query (mail/store:role inbox))))))

;; What arrives can be indexed before the run's own index, by a triage step
;; or a refresh, and the user can read mail meanwhile, so the count that
;; rose is the smaller of those at the run's start and before its index.
(define (%rose? unread at-start before-index)
  (and unread (> unread (min (or at-start 0) (or before-index 0)))))

;; The index runs after a failed or stopped sync too, so what arrived is
;; searchable, as mu4e indexes after a failed update.
(define (%run! quiet? line)
  (guard (c [else (set! %running #f) (raise c)])
    (let* ([at-start (%inbox-unread)]
           [failure (and line (not %stopped)
                         (cond [(%folder-gone) => mail/store:not-there-text] [else (%fetch! line)]))]
           [added-failure (%fetch-added!)]
           [failure (or failure added-failure)]
           [before-index (begin (set! %indexing #t) (%inbox-unread))]
           [index-failure #f]
           [added (guard (c [(error? c)
                             (set! index-failure (if (message-condition? c) (condition-message c) "the index failed"))
                             0])
                    (mail/store:index!))]
           [unread (%inbox-unread)]
           [message (or failure index-failure)]
           [status (cond [failure 'failed] [%stopped 'stopped] [index-failure 'failed] [%locked 'locked] [else 'ok])])
      (%log! (if index-failure (format "notmuch new: ~a" index-failure) (format "notmuch new: ~a new" added)))
      (%say-end quiet? status message unread (%rose? unread at-start before-index))
      (let ([result (%make-result status added message (time-second (current-time)))])
        (set! %last result)
        (set! %running #f)
        (finished result)))))

(define (%say-end quiet? status message unread rose?)
  (define (say-synced)
    (ask:message (if unread (format "Mail synced: ~a unread in the inbox" unread) "Mail synced")))
  (case status
    [(ok)
     (set! %said-failure #f)
     (when (or rose? (not quiet?)) (say-synced))]
    [(stopped) (unless %for-change? (ask:message "Mail sync stopped"))]
    [(locked) (unless quiet? (ask:message "Another sync is running"))]
    [else
     (cond
       [(not (and quiet? (equal? message %said-failure)))
        (set! %said-failure message)
        (ask:message (format "Mail sync failed: ~a" (clean-text message)))]
       [rose? (say-synced)])]))

;;; Fetching for the accounts added on the screen

(define (%end-of s part)
  (let ([n (string-length s)] [m (string-length part)])
    (let loop ([i 0]) (cond [(fx> (fx+ i m) n) #f] [(string=? (substring s i (fx+ i m)) part) (fx+ i m)] [else (loop (fx+ i 1))]))))

(define (%after s part) (let ([end (%end-of s part)]) (and end (substring s end (string-length s)))))

(define (%through s part) (let ([end (%end-of s part)]) (and end (substring s 0 end))))

;; A server also answers a sign-in with a fault of its own: with one of RFC
;; 5530's codes for it, or in words alone.
(define (%passing-fault? said)
  (let ([said (string-downcase said)])
    (exists (lambda (part) (%contains? said part))
      '("[unavailable]" "[serverbug]" "[inuse]" "[limit]" "temporar" "unavailable" "too many simultaneous" "too many connections"))))

;; IMAP command 'AUTHENTICATE PLAIN <authdata>' returned an error: NO
;; [AUTHENTICATIONFAILED] Authentication failed. The NO is isync 1.4's.
(define (%refused-text line)
  (and (or (%contains? line "'AUTHENTICATE ") (%contains? line "'LOGIN "))
       (let ([said (%after line %refusal)])
         (and said (not (%passing-fault? said))
              (let* ([said (if (%starts-with? said "NO ") (substring said 3 (string-length said)) said)])
                (%trim (or (and (%starts-with? said "[") (%after said "]")) said)))))))

;; A channel another program is fetching is neither fetched whole nor a
;; failure.
(define (%fetch-channel! a stage channel)
  (%stage! a stage)
  (let ([line (list "mbsync" "-V" "-c" mail/accounts:mbsync-file channel)] [locked-before %locked])
    (set! %error-line #f)
    (set! %locked #f)
    (set! %secrets (mail/accounts:secrets (mail/accounts:address a)))
    (%log! (%join line " "))
    (let* ([failure (%fetch! line)] [locked %locked])
      (set! %secrets '())
      (set! %locked (or locked locked-before))
      (cond
        [%no-room (%fail! a #f %no-room) (values #f %no-room)]
        [failure
         (let ([refused (%refused-text failure)])
           (%fail! a (and refused #t) (or refused failure))
           (values #f
             (string-append (mail/accounts:address a) ": "
               (if refused (mail/sign-in:refused-text (server-host (mail/accounts:receiving a)) refused) failure))))]
        [else
         (%stage! a #f)
         (values (not (or locked %stopped)) #f)]))))

(define %megabyte 1000000)

(define (%room-problem)
  (let ([folder (mail/accounts:folder)])
    (guard (c [(i/o-error? c) #f])
      (and (< (mail/drives:room folder) mail/accounts:least-room)
           (format "less than ~a MB is free on the drive of ~a, so no mail is fetched" (quotient mail/accounts:least-room %megabyte) (%short-path folder))))))

(define %seconds-between-looks 5)

(define (%while-room thunk)
  (let ([timer (timers:run-after %seconds-between-looks
                 (lambda ()
                   (let ([problem (and %process (%room-problem))])
                     (when (and problem %process)
                       (set! %no-room problem)
                       (processes:stop! %process))))
                 %seconds-between-looks)])
    (mail/cleanup:after thunk (lambda () (timers:cancel! timer)))))

(define (%index-now!)
  (set! %indexing #t)
  (guard (c [(mail/store:failed-condition? c) (void)]) (mail/store:index!))
  (set! %indexing #f))

(define (%fetch-all! accounts)
  (define failure #f)
  (define (fail! why) (unless failure (set! failure why)))
  ;; A channel can take hours, and a drive go meanwhile.
  (define (fetch accounts stage channel-of)
    (filter
      (lambda (a)
        (cond
          [(or %stopped %no-room) #f]
          [(mail/accounts:missing-folder) => (lambda (folder) (fail! (mail/store:not-there-text folder)) #f)]
          [else
           (let-values ([(whole? why) (%fetch-channel! a stage (channel-of a))])
             (fail! why)
             whole?)]))
      accounts))
  (let* ([with-inbox (fetch accounts 'inbox mail/accounts:inbox-channel)] [new (filter mail/accounts:expected with-inbox)])
    (unless (null? with-inbox) (%index-now!))
    (unless (null? new)
      (ask:message "The inbox is here")
      (inbox-here new))
    (for-each %note-fetched! (fetch with-inbox 'rest mail/accounts:folders-channel)))
  failure)

(define (%fetch-added!)
  (mail/accounts:prepared!)
  (%forget-removed!)
  (let ([accounts (remp account-held? (mail/accounts:in-use))])
    (cond
      [(or (null? accounts) %stopped) #f]
      [(mail/accounts:missing-folder) => mail/store:not-there-text]
      [(or (mail/accounts:isync-problem) (%room-problem))
       => (lambda (problem) (for-each (lambda (a) (%fail! a #f problem)) accounts) problem)]
      [else (%while-room (lambda () (%fetch-all! accounts)))])))

;; An index cannot be stopped, but nothing is fetched after it.
(define (%end-for-change!)
  (when (running?)
    (set! %for-change? #t)
    (set! %stopped #t)
    (when %process (processes:stop! %process))
    (join-task %runner)
    (void)))

;; The fetch is started before the change is told, or an account just added
;; would be drawn for a moment as one nothing fetches.
(define (%fetch-changed!)
  (when (pair? (mail/accounts:in-use)) (%start! #t))
  (account-changed))

(define (run)
  (for-each (lambda (a) (%state-held?-set! (%state-of a) #f)) (mail/accounts:in-use))
  (%start! #f))

(define (stop)
  (cond
    [(not (running?)) (ask:message "Mail is not syncing")]
    [%indexing (%say-running)]
    [else
     (set! %stopped #t)
     (when %process (processes:stop! %process))]))

(define (%short-path path)
  (let ([home (string-append (or (getenv "HOME") "") "/")])
    (if (%starts-with? path home) (string-append "~/" (substring path (string-length home) (string-length path))) path)))

(define (%program-check line)
  (let ([program (car line)])
    (cond
      [(not (processes:program-path program))
       (mail/store:make-check #f
         (if (%mbsync? line) (mail/store:not-installed-text program "isync" "fetches mail") (format "~a is not installed" program)))]
      [(not (%mbsync? line)) (mail/store:make-check #t (format "~a is installed" program))]
      [else
       (let-values ([(status output errors)
                     (guard (c [(error? c) (values c #f #f)])
                       (processes:run program '("--version") #f (processes:options [separate-stderr #t])))])
         (if (eqv? status 0)
             (mail/store:make-check #t (format "~a is installed" (%trim (utf8->string output))))
             (mail/store:make-check #f (format "~a does not run: it ~a" program (processes:status-text status)))))])))

;; isync 1.5 looks for isyncrc before .mbsyncrc.
(define (%configuration-check)
  (let* ([home (or (getenv "HOME") "")] [own (string-append home "/.mbsyncrc")]
         [file (find file-exists?
                 (list (string-append (or (getenv "XDG_CONFIG_HOME") (string-append home "/.config")) "/isyncrc") own))])
    (if file
        (mail/store:make-check #t (format "~a is there" (%short-path file)))
        (mail/store:make-check #f (format "~a is missing" (%short-path own))))))

(define (%users-checks line)
  (cond
    [(not line) '()]
    [(and (%mbsync? line)
          (not (exists (lambda (a) (or (%starts-with? a "-c") (%starts-with? a "--config"))) (cdr line))))
     (list (%program-check line) (%configuration-check))]
    [else (list (%program-check line))]))

(define (checks)
  (let ([written? (pair? (mail/store:written-accounts))] [problem (mail/accounts:isync-problem)])
    (append
      (if written? (%users-checks (command)) (list (%program-check '("mbsync"))))
      (if problem (list (mail/store:make-check #f problem)) '()))))

(define (%join strings separator)
  (if (null? strings)
      ""
      (apply string-append (car strings) (map (lambda (s) (string-append separator s)) (cdr strings)))))

(define (%trim s)
  (let* ([n (string-length s)]
         [start (let loop ([i 0]) (if (and (fx< i n) (char-whitespace? (string-ref s i))) (loop (fx+ i 1)) i))]
         [end (let loop ([i n]) (if (and (fx> i start) (char-whitespace? (string-ref s (fx- i 1)))) (loop (fx- i 1)) i))])
    (substring s start end)))

(define (%starts-with? s prefix)
  (and (fx>= (string-length s) (string-length prefix)) (string=? (substring s 0 (string-length prefix)) prefix)))

(define (%contains? s part)
  (let ([n (string-length s)] [m (string-length part)])
    (let loop ([i 0])
      (cond [(fx> (fx+ i m) n) #f] [(string=? (substring s i (fx+ i m)) part) #t] [else (loop (fx+ i 1))]))))

(hooks:add! mail/accounts:changing %end-for-change!)
(hooks:add! mail/accounts:changed %fetch-changed!)
(hooks:add! mail/accounts:password-kept (lambda (address) (%state-held?-set! (%state-at address) #f)))

;; A user's own interval has made a timer already.
(advice-add! plugins:configuration-loaded
  (lambda (next)
    (next)
    (unless %timer (%interval-changed (interval)))))
