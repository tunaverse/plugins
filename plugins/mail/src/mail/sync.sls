#!tuna
(import (mail store) (only (mail html) clean-text) (processes) (timers) (options) (scopes) (hooks) (ask) (buffers) (document))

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
      (set! %timer (call-as-owner %self (lambda () (timers:run-after 0 (lambda () (%start! #t)) value)))))))

;; -V names each channel above its errors, which name no account.
(options:define-option command '("mbsync" "-V" "--all") (lambda (v) (or (not v) (processes:command-line? v)))
  "The sync program and its arguments, run with no shell, or #f for a run that only indexes.")

(options:define-option interval #f (lambda (v) (or (not v) (and (real? v) (positive? v) (not (infinite? v)))))
  "Seconds between syncs while Tuna runs, or #f for none; setting a number starts a sync at once."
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

(define (%begin-log! line)
  (let ([b (%log-buffer)])
    (buffers:splice! b 1 (%log-end b) (document:from-datum ""))
    (%log! (if line (%join line " ") "notmuch new"))))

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

(define (%note-error! line)
  (cond
    [(and (%starts-with? line "Error: channel ") (%contains? line " is locked")) (set! %locked #t)]
    ;; isync writes its notices to standard error too, with no common
    ;; prefix for its warnings, so only a notice is passed over.
    [(or %error-line (string=? (%trim line) "") (%contains? (string-downcase line) "notice:")) (void)]
    [else (set! %error-line line)]))

(define (%receiver note!)
  (processes:line-receiver
    (lambda (line end)
      (unless (eof-object? line)
        (%log! line)
        (note! line)))))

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

(define (%start! quiet?)
  (if (running?)
      (unless quiet? (%say-running))
      (let ([line (command)])
        (%begin-log! line)
        (set! %indexing (not line))
        (set! %stopped #f)
        (set! %process #f)
        (set! %error-line #f)
        (set! %locked #f)
        (set! %minutes 0)
        (unless quiet? (ask:message "Syncing mail…"))
        (set! %runner (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%run! quiet? line))))))
        (set! %running #t))))

(define (%start-program! line on-exit)
  (if (%names-channels? line)
      (processes:start (car line) (cdr line)
        (%receiver (lambda (line) (unless (%progress? line) (%note-error! line))))
        on-exit (processes:options [query-on-exit #f]))
      (processes:start (car line) (cdr line) (%receiver (lambda (line) (void))) on-exit
        (processes:options [query-on-exit #f]) (%receiver %note-error!))))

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
           [failure (and line (not %stopped) (%fetch! line))]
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
    [(stopped) (ask:message "Mail sync stopped")]
    [(locked) (unless quiet? (ask:message "Another sync is running"))]
    [else
     (cond
       [(not (and quiet? (equal? message %said-failure)))
        (set! %said-failure message)
        (ask:message (format "Mail sync failed: ~a" (clean-text message)))]
       [rose? (say-synced)])]))

(define (run) (%start! #f))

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
         (format (if (%mbsync? line) "~a is not installed; install your system's isync package, which has it" "~a is not installed")
           program)
         #f)]
      [(not (%mbsync? line)) (mail/store:make-check #t (format "~a is installed" program) #f)]
      [else
       (let-values ([(status output errors)
                     (guard (c [(error? c) (values c #f #f)])
                       (processes:run program '("--version") #f (processes:options [separate-stderr #t])))])
         (if (eqv? status 0)
             (mail/store:make-check #t (format "~a is installed" (%trim (utf8->string output))) #f)
             (mail/store:make-check #f (format "~a does not run: it ~a" program (processes:status-text status)) #f)))])))

;; isync 1.5 looks for isyncrc before .mbsyncrc.
(define (%configuration-check)
  (let* ([home (or (getenv "HOME") "")] [own (string-append home "/.mbsyncrc")]
         [file (find file-exists?
                 (list (string-append (or (getenv "XDG_CONFIG_HOME") (string-append home "/.config")) "/isyncrc") own))])
    (if file
        (mail/store:make-check #t (format "~a is there" (%short-path file)) #f)
        (mail/store:make-check #f (format "~a is missing" (%short-path own)) "mbsyncrc"))))

(define (checks)
  (let ([line (command)])
    (cond
      [(not line) '()]
      [(and (%mbsync? line)
            (not (exists (lambda (a) (or (%starts-with? a "-c") (%starts-with? a "--config"))) (cdr line))))
       (list (%program-check line) (%configuration-check))]
      [else (list (%program-check line))])))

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
