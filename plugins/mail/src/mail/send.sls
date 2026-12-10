#!tuna
(import (mail store) (processes) (timers) (options) (hooks) (tables) (ask) (plugins) (only (plugins locks) try-lock-file! unlock-file!)
        (only (host) host-sync-file!))

(define %self (current-owner))

(options:define-option program '("msmtp") processes:command-line?
  "The sending program and its leading arguments, run with no shell; it takes msmtp's options.")

;; msmtp reads the value as a C int. 600 is RFC 5321 §4.5.3.2's longest
;; client timeout, for the server's reply to the message's end; msmtp has
;; one timeout for every read and write, so a shorter one cuts that wait.
(options:define-option timeout 600 (lambda (v) (and (fixnum? v) (fx<= 1 v 2147483647)))
  "Seconds msmtp waits for each read from or write to the server; a run ends after three times this.")

(hooks:define-hook accepted
  "Called with an item once the server has taken it and its sent copy is filed, or could not be.")

(hooks:define-hook failed
  "Called with an item when it becomes failed or unknown.")

(define-enumeration state (queued submitting accepted failed unknown) %state-set)

(define-record-type (%item %make-item item?)
  (sealed #t)
  (fields id account-name sender recipients replying-to submitted (mutable state) (mutable error)))

(define (%check-item who v) (unless (item? v) (assertion-violation who "not an outbox item" v)))

(define (item-id v) (%check-item 'mail/send:item-id v) (%item-id v))
(define (item-sender v) (%check-item 'mail/send:item-sender v) (%item-sender v))
(define (item-recipients v) (%check-item 'mail/send:item-recipients v) (%item-recipients v))
(define (item-replying-to v) (%check-item 'mail/send:item-replying-to v) (%item-replying-to v))
(define (item-submitted v) (%check-item 'mail/send:item-submitted v) (%item-submitted v))
(define (item-state v) (%check-item 'mail/send:item-state v) (%item-state v))
(define (item-error v) (%check-item 'mail/send:item-error v) (%item-error v))

(define (item-account v)
  (%check-item 'mail/send:item-account v)
  (tables:ref mail/store:accounts (%item-account-name v)))

(define (item-bytes v)
  (%check-item 'mail/send:item-bytes v)
  (%read-bytes (%path v ".eml")))

;; Saved data is written later, on another thread, so a crash could lose
;; a message the composer was told was queued, or send again one whose
;; run had begun; each item's files are on disk before either counts.
(define %folder (string-append (plugins:data-folder) "/mail/outbox"))

(define (%id-path id extension) (string-append %folder "/" id extension))

(define (%path item extension) (%id-path (%item-id item) extension))

(define (%item->bytes item state error)
  (string->utf8
    (parameterize ([print-level #f] [print-length #f] [print-radix 10] [print-graph #f])
      (format "~s\n"
        (list (cons 'account (%item-account-name item)) (cons 'sender (%item-sender item))
              (cons 'recipients (%item-recipients item)) (cons 'replying-to (%item-replying-to item))
              (cons 'submitted (%item-submitted item)) (cons 'state state) (cons 'error error))))))

(define (%item-from-datum id datum)
  (let ([field (lambda (name check)
                 (let ([pair (and (list? datum) (assq name datum))])
                   (and pair (check (cdr pair)) pair)))]
        [string-or-false? (lambda (v) (or (not v) (string? v)))])
    (let ([account (field 'account string?)]
          [sender (field 'sender string?)]
          [recipients (field 'recipients (lambda (v) (or (not v) (and (list? v) (for-all string? v)))))]
          [replying-to (field 'replying-to string-or-false?)]
          [submitted (field 'submitted (lambda (v) (and (integer? v) (exact? v))))]
          [state (field 'state %state?)]
          [error (field 'error string-or-false?)])
      (and account sender recipients replying-to submitted state error
           (%make-item id (cdr account) (cdr sender) (cdr recipients) (cdr replying-to) (cdr submitted)
                       (cdr state) (cdr error))))))

(define (%read-bytes path)
  (call-with-port (open-file-input-port path)
    (lambda (p) (let ([b (get-bytevector-all p)]) (if (eof-object? b) #vu8() b)))))

;; An item's message is deleted before its state and written before it,
;; so a state without its message is an item being deleted.
(define (%read-state id)
  (let ([path (%id-path id ".ss")])
    (if (not (file-exists? (%id-path id ".eml")))
        'gone
        (guard (c [(or (i/o-error? c) (lexical-violation? c) (i/o-decoding-error? c))
                   (if (file-exists? path) 'unreadable 'gone)])
          (let ([datum (get-datum (open-bytevector-input-port (%read-bytes path)
                                    (make-transcoder (utf-8-codec) (eol-style none) (error-handling-mode raise))))])
            (or (and (not (eof-object? datum)) (%item-from-datum id datum)) 'unreadable))))))

(define (%folder-names) (if (file-directory? %folder) (directory-list %folder) '()))

(define (%name-id name)
  (let ([parts (%split name #\.)])
    (and (fx>= (length parts) 5)
         (for-all (lambda (part) (and (fx> (string-length part) 0) (for-all char-numeric? (string->list part))))
                  (list-head parts 4))
         (%join (list-head parts 4) "."))))

(define (%item-ids)
  (let ([names (%folder-names)])
    (list-sort string<?
      (%filter-map (lambda (name)
                     (let ([id (%name-id name)])
                       (and id (string=? name (string-append id ".ss")) (member (string-append id ".eml") names) id)))
                   names))))

(define %c-open
  (begin
    (load-shared-object #f)
    (foreign-procedure (__varargs_after 2) "open" (string int int) int)))

(define %c-close (foreign-procedure "close" (int) int))

;; Some file systems cannot flush a folder; the files are flushed anyway.
(define (%sync-folder! folder)
  (let ([fd (%c-open folder 0 0)])
    (when (fx>= fd 0)
      (host-sync-file! fd)
      (%c-close fd))))

;; A new folder is a new entry in its parent, which is lost with the
;; folder's files unless the parent is flushed too.
(define (%make-folder! folder)
  (unless (file-directory? folder)
    (%make-folder! (path-parent folder))
    (guard (c [(file-directory? folder) (void)])
      (mkdir folder #o700))
    (%sync-folder! (path-parent folder))))

;; The file is flushed before the rename, or the rename can reach the
;; disk before the data it names; the folder is flushed after it, or the
;; rename itself can be lost.
(define (%write-file! path bytes)
  (let ([temporary (format "~a.~a.~a.new" path (get-process-id) (get-thread-id))])
    (guard (c [#t (delete-file temporary #f) (raise c)])
      (let ([port (open-file-output-port temporary
                    (file-options no-fail perm-no-group-read perm-no-group-write perm-no-other-read perm-no-other-write))])
        (dynamic-wind
          void
          (lambda ()
            (put-bytevector port bytes)
            (flush-output-port port)
            (unless (fx= (host-sync-file! (port-file-descriptor port)) 0)
              (error 'mail/send (format "cannot write ~a to disk" path))))
          (lambda () (close-port port))))
      (rename-file temporary path))
    (%sync-folder! (path-parent path))))

;; A raise in a task is reported where it ends, and again by whoever
;; handles it, so a task's raise is carried back to the caller as a value.
(define (%caught thunk)
  (guard (c [#t (cons 'raised c)])
    (call-with-values thunk (lambda results (cons 'returned results)))))

(define (%result who how detail)
  (if (eq? how 'returned)
      (if (eq? (car (car detail)) 'raised) (raise (cdr (car detail))) (apply values (cdr (car detail))))
      (error who (format "the outbox's work was ~a" how))))

;; Flushing waits on the disk, which must not hold the main thread.
(define (%on-thread thunk)
  (let-values ([(how detail) (join-task (fork-task (lambda (restore) (%caught thunk))))])
    (%result 'mail/send how detail)))

(define (%save-as! item state error)
  (let ([bytes (%item->bytes item state error)])
    (%on-thread (lambda () (%write-file! (%path item ".ss") bytes)))))

(define (%save! item) (%save-as! item (%item-state item) (%item-error item)))

(define (%delete-files! item)
  (%on-thread
    (lambda ()
      (for-each (lambda (extension) (delete-file (%path item extension) #f)) '(".eml" ".ss" ".lock"))
      (%sync-folder! %folder))))

;; A cancel that landed in the caller between a message's write and its
;; registration, or between a retry's write and its new state, would
;; leave the disk and the outbox apart; the work runs in a task of the
;; outbox's own, which no command's cancel reaches, and the caller waits
;; for it. A raise no caller is left to take is reported.
(define (%in-own-task thunk)
  (let* ([result #f]
         [abandoned? #f]
         [task (call-as-owner %self
                 (lambda ()
                   (spawn-task
                     (lambda (restore)
                       (set! result (%caught thunk))
                       (when (and abandoned? (eq? (car result) 'raised))
                         (report (cdr result)))))))])
    (guard (c [(cancelled? c)
               (set! abandoned? #t)
               (when (and result (eq? (car result) 'raised))
                 (report (cdr result)))
               (raise c)])
      (join-task task))
    (unless result (error 'mail/send "the outbox's work did not end"))
    (if (eq? (car result) 'raised) (raise (cdr result)) (apply values (cdr result)))))

;; Two Tunas may share one data folder. Each item has a lock file, held by
;; whichever Tuna writes or sends the item, as a mail spooler locks a
;; queued message while it delivers it; another Tuna leaves a held item
;; alone. A lock ends with its process, so a crash leaves none held.
(define (%try-lock id) (try-lock-file! (%id-path id ".lock") 'exclusive))

;; A paused task on the main thread runs its winders at each pause, so a
;; lock held across pauses is released by a guard and on return; the
;; outbox's tasks are never cancelled, and a stop at exit ends the process,
;; whose locks end with it.
(define (%holding item lock thunk)
  (call-with-values
    (lambda () (guard (c [#t (%release! item lock) (raise c)]) (thunk)))
    (lambda results (%release! item lock) (apply values results))))

;; A sender that found the item held passed it over; once it is free and
;; still queued, it is offered again.
(define (%release! item lock)
  (unlock-file! lock)
  (when (and (memq item %items) (eq? (%item-state item) (state queued)))
    (hashtable-delete! %passed item)
    (%start-runner! (%item-account-name item))))

;; Returns the item's lock, the item brought up to date from its files,
;; or #f when another holds it or its files are gone, which drops it. A
;; free lock while the files say submitting was left by a Tuna that ended
;; during the run, which may have sent the message.
(define (%claim! item on-ended)
  (let ([lock (%try-lock (%item-id item))])
    (and lock
         (guard (c [#t (unlock-file! lock) (raise c)])
           (let ([found (%on-thread (lambda () (%read-state (%item-id item))))])
             (cond
               [(item? found)
                (%item-state-set! item (%item-state found))
                (%item-error-set! item (%item-error found))
                (when (eq? (%item-state item) (state submitting))
                  (%item-state-set! item (state unknown))
                  (%item-error-set! item "Tuna ended while it was being sent")
                  (%save! item)
                  (on-ended item))
                lock]
               [(eq? found 'gone)
                (set! %items (remq item %items))
                (%on-thread (lambda () (delete-file (%path item ".lock") #f)))
                (unlock-file! lock)
                #f]
               [else (unlock-file! lock) #f]))))))

(define (%tell-ended! item)
  (ask:message "Not known whether 1 message went out before Tuna ended; it is in the outbox")
  (failed item))

(define %items '())

(define (%state? v) (and (memq v (enum-set->list (enum-set-universe (%state-set)))) #t))

(define items
  (case-lambda
    [() %items]
    [(wanted)
     (unless (%state? wanted) (assertion-violation 'mail/send:items "not an outbox state" wanted))
     (filter (lambda (item) (eq? (%item-state item) wanted)) %items)]))

(define (%account-name who account)
  (unless (mail/store:account? account) (assertion-violation who "not an account" account))
  (let ([entry (find (lambda (e) (eq? (cdr e) account)) (tables:entries mail/store:accounts))])
    (unless entry (assertion-violation who "not an account of mail/store:accounts" account))
    (car entry)))

(define (%header-lines bytes)
  (let* ([n (bytevector-length bytes)]
         [end (let loop ([i 0])
                (cond
                  [(fx>= (fx+ i 1) n) n]
                  [(and (fx= (bytevector-u8-ref bytes i) 10)
                        (or (fx= (bytevector-u8-ref bytes (fx+ i 1)) 10)
                            (and (fx< (fx+ i 2) n) (fx= (bytevector-u8-ref bytes (fx+ i 1)) 13)
                                 (fx= (bytevector-u8-ref bytes (fx+ i 2)) 10))))
                   i]
                  [else (loop (fx+ i 1))]))]
         [header (make-bytevector end)])
    (bytevector-copy! bytes 0 header 0 end)
    (%lines (utf8->string header))))

(define (%has-field? header name)
  (let ([prefix (string-append name ":")])
    (exists (lambda (line) (%prefix-ci? prefix line)) header)))

(define (%check-recipients who recipients)
  (unless (or (not recipients)
              (and (list? recipients) (pair? recipients)
                   (for-all (lambda (r) (and (string? r) (fx> (string-length r) 0) (processes:command-line? (list r))))
                            recipients)))
    (assertion-violation who "not #f or a non-empty list of addresses" recipients)))

(define (%new-id)
  (let ([now (current-time)])
    (let loop ([n 0])
      (let ([id (format "~10,'0d.~9,'0d.~a.~a" (time-second now) (time-nanosecond now) (get-process-id) n)])
        (if (exists (lambda (item) (string=? (%item-id item) id)) %items)
            (loop (fx+ n 1))
            id)))))

(define submit
  (case-lambda
    [(account bytes)
     (unless (mail/store:account? account) (assertion-violation 'mail/send:submit "not an account" account))
     (submit account bytes (car (mail/store:account-addresses account)) #f #f)]
    [(account bytes sender recipients replying-to)
     (define who 'mail/send:submit)
     (let ([name (%account-name who account)])
       (unless (bytevector? bytes) (assertion-violation who "not a bytevector" bytes))
       (unless (string? sender) (assertion-violation who "not an address" sender))
       (%check-recipients who recipients)
       (unless (or (not replying-to) (string? replying-to)) (assertion-violation who "not a message id or #f" replying-to))
       (let ([header (%header-lines bytes)])
         (unless (%has-field? header "message-id") (error who "a message to send needs a Message-ID"))
         (unless (%has-field? header "date") (error who "a message to send needs a Date"))
         (unless (exists (lambda (a) (string-ci=? a sender)) (mail/store:account-addresses account))
           (error who (format "~a is not an address of ~a" sender name)))
         (%in-own-task
           (lambda ()
             (let ([item (%make-item (%new-id) name sender recipients replying-to (time-second (current-time))
                           (state queued) #f)])
               (%on-thread (lambda () (%make-folder! %folder)))
               (let ([lock (%try-lock (%item-id item))])
                 (unless lock (error who "a new message's lock is held"))
                 (guard (c [#t (unlock-file! lock) (raise c)])
                   (let ([state-bytes (%item->bytes item (state queued) #f)])
                     (%on-thread
                       (lambda ()
                         (%write-file! (%path item ".eml") bytes)
                         (%write-file! (%path item ".ss") state-bytes)))))
                 (set! %items (append %items (list item)))
                 (%release! item lock))
               item)))))]))

(define (%check-outbox-item who item)
  (%check-item who item)
  (unless (memq item %items) (error who "This message is not in the outbox")))

(define (%refuse-unclaimed who item)
  (if (memq item %items)
      (error who "This message is being sent")
      (error who "This message is not in the outbox")))

(define (retry item)
  (define who 'mail/send:retry)
  (%check-outbox-item who item)
  (let loop ([confirmed? #f])
    (when (and (eq? (%in-own-task (lambda () (%retry! who item confirmed?))) 'unconfirmed)
               (ask:y-or-n? "This message may have been sent. Send it again?"))
      (loop #t))))

;; The question is asked with the lock released, since an answer can take
;; any time, and the state is read again once it is taken back.
(define (%retry! who item confirmed?)
  (let ([lock (%claim! item %tell-ended!)])
    (unless lock (%refuse-unclaimed who item))
    (%holding item lock
      (lambda ()
        (case (%item-state item)
          [(failed) (%requeue! item) 'queued]
          [(unknown) (if confirmed? (begin (%requeue! item) 'queued) 'unconfirmed)]
          [(accepted) (%file-again! item) 'filed]
          [else (error who "Only a failed or unknown message can be sent again")])))))

(define (cancel item)
  (define who 'mail/send:cancel)
  (%check-outbox-item who item)
  (%in-own-task
    (lambda ()
      (let ([lock (%claim! item %tell-ended!)])
        (unless lock (%refuse-unclaimed who item))
        (set! %items (remq item %items))
        (%holding item lock (lambda () (%delete-files! item)))))))

;; The disk says queued before the item does, so no sender takes it while
;; its state is still being written.
(define (%requeue! item)
  (%save-as! item (state queued) #f)
  (%item-state-set! item (state queued))
  (%item-error-set! item #f))

(define %runners (make-hashtable string-hash string=?))

(define %passed (make-eq-hashtable))

(define (%start-runner! name)
  (let ([runner (hashtable-ref %runners name #f)])
    (unless (and runner (not (eq? (task-state runner) 'done)))
      (hashtable-set! %runners name
        (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%run-queue name)))))))))

(define (%run-queue name)
  (for-each (lambda (item) (when (string=? (%item-account-name item) name) (hashtable-delete! %passed item))) %items)
  (let loop ()
    (let ([item (find (lambda (i) (and (eq? (%item-state i) (state queued)) (string=? (%item-account-name i) name)
                                       (not (hashtable-ref %passed i #f))))
                      %items)])
      (when item
        (let ([lock (%claim! item %tell-ended!)])
          (cond
            [(not lock) (when (memq item %items) (hashtable-set! %passed item #t))]
            [(eq? (%item-state item) (state queued)) (%send! item lock)]
            [else (%release! item lock)]))
        (loop)))))

(define (%send! item lock)
  (%holding item lock
    (lambda ()
      (let ([account (tables:ref mail/store:accounts (%item-account-name item))]
            [name (car (program))])
        (cond
          [(not account) (%end! item (state failed) (format "there is no mail account ~a" (%item-account-name item)))]
          [(not (processes:program-path name)) (%end! item (state failed) (format "could not start ~a" name))]
          [(guard (c [(error? c) (%end! item (state failed) (format "the outbox cannot be read: ~a" (%condition-text c))) #f])
             (%on-thread (lambda () (%read-bytes (%path item ".eml")))))
           => (lambda (bytes) (%submit-bytes! item account bytes))])))))

(define (%submit-bytes! item account bytes)
  (%item-state-set! item (state submitting))
  (when (guard (c [(error? c) (%end! item (state failed) (format "the outbox cannot be written: ~a" (%condition-text c))) #f])
          (%save! item)
          #t)
    (ask:message "Sending mail…")
    (let-values ([(outcome reason) (call-with-values (lambda () (%run-program item bytes)) %outcome)])
      (if (eq? outcome (state accepted))
          (%accepted! item account)
          (%end! item outcome reason)))))

(define (%arguments item seconds)
  (append (cdr (program))
          (list (format "--timeout=~a" seconds) "--logfile=-" (string-append "--from=" (%item-sender item))
                "--remove-bcc-headers=on")
          (let ([recipients (%item-recipients item)])
            (if recipients (cons "--" recipients) '("-t")))))

;; msmtp's messages are translated; the outcome is told by their English
;; text.
(define %environment '(("LC_ALL" . "C")))

;; RFC 5321 §4.5.3.2's client timeouts for one message add up to thirty
;; minutes (greeting 5, MAIL 5, RCPT 5, DATA 2, a data block 3, the end
;; 10), three times its longest, so a run ends after three timeouts.
;; msmtp's own timeout never ends a TLS session in its GnuTLS builds, which
;; retry a timed-out read or write for ever.
(define (%deadline seconds) (* 3 seconds))

(define (%run-program item bytes)
  (let ([line (program)] [seconds (timeout)] [output '()] [errors '()] [ended? #f] [overdue? #f])
    (let ([status
           (suspend
             (lambda (resume)
               (call-as-owner %self
                 (lambda ()
                   (let* ([deadline #f]
                          [process
                           (processes:start (car line) (%arguments item seconds)
                             (lambda (piece end) (unless (eof-object? piece) (set! output (cons piece output))))
                             (lambda (status)
                               (set! ended? #t)
                               (when deadline (timers:cancel! deadline))
                               (resume (lambda () status)))
                             (processes:options [environment %environment])
                             (lambda (piece end) (unless (eof-object? piece) (set! errors (cons piece errors)))))])
                     (unless ended?
                       (set! deadline
                         (timers:run-after (%deadline seconds)
                           (lambda ()
                             (unless ended?
                               (set! overdue? #t)
                               (processes:stop! process))))))
                     (processes:send! process bytes)
                     (processes:close-input! process))))))])
      (values status (%text output) (%text errors) (and overdue? (%deadline seconds))))))

(define (%text pieces)
  (let-values ([(out done) (open-bytevector-output-port)])
    (for-each (lambda (piece) (put-bytevector out piece)) (reverse pieces))
    (utf8->string (done))))

;; Each of these comes before the server can have taken the message:
;; before the message's end reached it, as in the set-up of TLS and of
;; authentication, or as its refusal of the end, which needs its own
;; check of the reply.
(define %not-sent-prefixes
  '("cannot connect to " "cannot get initial OK message from server" "SMTP server does not accept "
    "TLS handshake failed" "TLS certificate verification failed" "TLS certificate check failed"
    "cannot get TLS certificate info" "cannot initialize TLS session" "cannot initialize libtls"
    "cannot create TLS context" "cannot create a TLS structure" "cannot set credentials for TLS session"
    "cannot set default priority for TLS session" "cannot set X509 " "cannot set the file descriptor for TLS"
    "cannot set TLS method" "cannot load certificate file " "cannot load key file " "cannot load trust file "
    "the server does not support TLS via the STARTTLS command" "command STARTTLS failed"
    "the server does not support authentication" "the server does not support DSN"
    "authentication failed" "authentication method " "cannot use a secure authentication method"
    "cannot find a usable authentication method" "GNU SASL: " "command AUTH "
    "the server does not accept mail data"))

;; A write msmtp could not finish, which is how its timeout ends a write,
;; leaves the message's end unwritten, since msmtp writes nothing after it.
(define %unfinished-writes '("network write error" "network write error: the operation timed out"))

(define (%not-sent? text status)
  (or (exists (lambda (prefix) (%prefix? prefix text)) %not-sent-prefixes)
      (and (member text %unfinished-writes) #t)
      (and (or (%prefix? "recipient address " text) (%prefix? "envelope from address " text))
           (%suffix? " not accepted by the server" text))
      (and (%prefix? "the server did not accept the mail" text) status
           (fx> (string-length status) 0) (memv (string-ref status 0) '(#\4 #\5)) #t)))

;; msmtp logs each run that tries to send, so a run with no log line
;; stopped before it tried, as at a configuration error.
(define (%outcome status output errors overdue)
  (let ([name (car (program))])
    (cond
      [(eqv? status 0) (values (state accepted) #f)]
      [(condition? status) (values (state failed) (format "could not start ~a" name))]
      [(and overdue (fx< status 0)) (values (state unknown) (format "~a did not finish within ~a seconds" name overdue))]
      [(fx< status 0) (values (state unknown) (format "~a ~a" name (processes:status-text status)))]
      [(%log-line output)
       => (lambda (line)
            (let-values ([(smtp-status server error-text) (%log-fields line)])
              (if error-text
                  (values (if (%not-sent? error-text smtp-status) (state failed) (state unknown))
                          (if server
                              (string-append error-text ": " (%replace-all server "\\n" "; "))
                              error-text))
                  (values (state unknown) (format "~a ~a" name (processes:status-text status))))))]
      [else
       (values (state failed)
         (let ([line (find (lambda (l) (not (string=? (%trim l) ""))) (%lines errors))])
           (cond
             [(not line) (format "~a ~a" name (processes:status-text status))]
             [(%prefix? "msmtp: " line) (substring line 7 (string-length line))]
             [else line])))])))

(define (%log-line output)
  (find (lambda (line) (%find-string line " exitcode=")) (reverse (%lines output))))

;; msmtp ends its line with smtpstatus=N smtpmsg='…' errormsg='…'
;; exitcode=…, each part there only when it applies, after the
;; recipients, which it writes as given; a quote inside a quoted field is
;; made a question mark. So the fields are read from the end.
(define (%log-fields line)
  (let* ([end (%last-index line " exitcode=" (string-length line))]
         [error-at (and end (%quoted-field-start line "errormsg" end))]
         [error-text (and error-at (substring line (fx+ error-at 11) (fx- end 1)))]
         [server-end (or error-at end)]
         [server-at (and server-end (%quoted-field-start line "smtpmsg" server-end))]
         [server (and server-at (substring line (fx+ server-at 10) (fx- server-end 1)))]
         [status-at (and server-at (%last-index line " smtpstatus=" server-at))]
         [smtp-status (and status-at (substring line (fx+ status-at 12) server-at))])
    (values smtp-status server error-text)))

(define (%quoted-field-start line name end)
  (and (fx> end 0) (char=? (string-ref line (fx- end 1)) #\')
       (let ([at (%last-index line (string-append " " name "='") end)])
         (and at (not (%find-string (substring line (fx+ at (fx+ (string-length name) 3)) (fx- end 1)) "'")) at))))

(define (%end! item outcome reason)
  (%item-state-set! item outcome)
  (%item-error-set! item reason)
  (guard (c [(error? c) (report c)])
    (%save! item))
  (ask:message
    (if (eq? outcome (state failed))
        (format "Could not send mail: ~a" reason)
        (format "Not known whether the mail went out: ~a" reason)))
  (failed item))

;; Until the copy is filed the disk keeps the message as sent with its
;; copy unfiled, so a Tuna that ends meanwhile leaves it accepted, which
;; retry files, rather than submitting, which the next start would call
;; unknown.
(define (%accepted! item account)
  (%item-state-set! item (state accepted))
  (guard (c [(error? c) (report c)])
    (%save-as! item (state accepted) "its copy was not filed before Tuna ended"))
  (let ([replying-to (%item-replying-to item)])
    (when replying-to
      (guard (c [(and (error? c) (message-condition? c))
                 (report-warning 'mail/send "could not tag ~a replied: ~a" replying-to (%condition-text c))])
        (mail/store:tag! (string-append "id:" (%xapian-quoted replying-to)) '("+replied")))))
  (%finish-accepted! item (%file-copy! item account) "Mail sent")
  (accepted item))

(define (%file-again! item)
  (let ([account (tables:ref mail/store:accounts (%item-account-name item))])
    (unless account
      (error 'mail/send:retry (format "there is no mail account ~a" (%item-account-name item))))
    (%finish-accepted! item (%file-copy! item account) "Filed the sent mail's copy")))

;; A copy that cannot be filed keeps the message in the outbox, or the
;; message sent would be lost.
(define (%file-copy! item account)
  (let ([failure
         (and (string? (mail/store:account-folder account (mail/store:role sent)))
              (guard (c [(and (error? c) (message-condition? c)) (%condition-text c)])
                (mail/store:insert! account (mail/store:role sent) (%on-thread (lambda () (%read-bytes (%path item ".eml"))))
                  '("+sent" "-unread"))
                #f))])
    (when failure
      (%item-error-set! item (format "its copy was not filed: ~a" failure))
      (guard (c [(error? c) (report c)])
        (%save! item)))
    (not failure)))

(define (%finish-accepted! item filed? done)
  (cond
    [filed?
     (set! %items (remq item %items))
     (%item-error-set! item #f)
     (guard (c [(error? c) (report c)])
       (%delete-files! item))
     (ask:message done)]
    [else (ask:message (string-append "Mail sent; " (%item-error item)))]))

;; Chez's own input and output errors put the file in an irritant that
;; their message formats.
(define (%condition-text c)
  (let ([message (if (message-condition? c) (condition-message c) "an error")])
    (if (and (irritants-condition? c) (pair? (condition-irritants c)) (%find-string message "~"))
        (guard (e [(violation? e) message]) (apply format message (condition-irritants c)))
        message)))

(define (%xapian-quoted s) (string-append "\"" (%replace-all s "\"" "\"\"") "\""))

;; A crash can leave a temporary, or a message without its state; the
;; Tuna that takes an item's lock deletes them, listing the item's files
;; again under the lock, since a Tuna that held it may have finished it.
(define (%clean-leftovers!)
  (for-each
    (lambda (id)
      (let ([lock (%try-lock id)])
        (when lock
          (guard (c [#t (unlock-file! lock) (raise c)])
            (%on-thread
              (lambda ()
                (let* ([own (filter (lambda (name) (equal? (%name-id name) id)) (%folder-names))]
                       [complete? (and (member (string-append id ".eml") own) (member (string-append id ".ss") own) #t)])
                  (for-each (lambda (name) (delete-file (string-append %folder "/" name) #f))
                            (if complete? (filter (lambda (name) (%suffix? ".new" name)) own) own))
                  (%sync-folder! %folder)))))
          (unlock-file! lock))))
    (let ([names (%folder-names)])
      (%unique
        (%filter-map
          (lambda (name)
            (let ([id (%name-id name)])
              (and id
                   (or (%suffix? ".new" name)
                       (not (and (member (string-append id ".eml") names) (member (string-append id ".ss") names))))
                   id)))
          names)))))

;; An item submitting when its Tuna ended may have gone out, so it is
;; never sent again by itself; one another Tuna sends now is left to it.
;; The lock taken here is kept until the new state is on disk. Queued
;; items are sent once the configuration that defines their accounts has
;; run, which this body comes before.
(define (%restore!)
  (let ([ended '()])
    (set! %items
      (%filter-map
        (lambda (id)
          (let* ([lock (%try-lock id)] [found (%read-state id)])
            (when (eq? found 'unreadable)
              (report-warning 'mail/send "~a cannot be read, so the outbox leaves it out" (%id-path id ".ss")))
            (cond
              [(and lock (item? found) (eq? (%item-state found) (state submitting)))
               (%item-state-set! found (state unknown))
               (%item-error-set! found "Tuna ended while it was being sent")
               (set! ended (cons (cons found lock) ended))]
              [lock (unlock-file! lock)])
            (and (item? found) found)))
        (%item-ids)))
    (spawn-task
      (lambda (restore)
        (for-each
          (lambda (entry)
            (%holding (car entry) (cdr entry)
              (lambda () (guard (c [(error? c) (report c)]) (%save! (car entry))))))
          (reverse ended))
        (guard (c [(error? c) (report c)])
          (%clean-leftovers!))
        (unless (null? ended)
          (ask:message
            (if (null? (cdr ended))
                "Not known whether 1 message went out before Tuna ended; it is in the outbox"
                (format "Not known whether ~a messages went out before Tuna ended; they are in the outbox"
                  (length ended)))))
        (for-each (lambda (entry) (failed (car entry))) (reverse ended))
        (for-each (lambda (item)
                    (when (eq? (%item-state item) (state queued))
                      (%start-runner! (%item-account-name item))))
                  %items)))))

(define (%filter-map f l)
  (let loop ([l l] [acc '()])
    (if (null? l) (reverse acc) (let ([v (f (car l))]) (loop (cdr l) (if v (cons v acc) acc))))))

(define (%unique strings)
  (fold-left (lambda (seen s) (if (member s seen) seen (append seen (list s)))) '() strings))

(define (%prefix? prefix s)
  (and (fx>= (string-length s) (string-length prefix)) (string=? (substring s 0 (string-length prefix)) prefix)))

(define (%prefix-ci? prefix s)
  (and (fx>= (string-length s) (string-length prefix)) (string-ci=? (substring s 0 (string-length prefix)) prefix)))

(define (%suffix? suffix s)
  (let ([n (string-length s)] [m (string-length suffix)])
    (and (fx>= n m) (string=? (substring s (fx- n m) n) suffix))))

(define (%find-string s part)
  (let ([n (string-length s)] [m (string-length part)])
    (let loop ([i 0])
      (cond [(fx> (fx+ i m) n) #f] [(string=? (substring s i (fx+ i m)) part) i] [else (loop (fx+ i 1))]))))

(define (%last-index s part end)
  (let ([m (string-length part)])
    (let loop ([i (fx- end m)])
      (cond [(fx< i 0) #f] [(string=? (substring s i (fx+ i m)) part) i] [else (loop (fx- i 1))]))))

(define (%replace-all s old new)
  (let ([i (%find-string s old)])
    (if i
        (string-append (substring s 0 i) new (%replace-all (substring s (fx+ i (string-length old)) (string-length s)) old new))
        s)))

(define (%trim s)
  (let* ([n (string-length s)]
         [start (let loop ([i 0]) (if (and (fx< i n) (char-whitespace? (string-ref s i))) (loop (fx+ i 1)) i))]
         [end (let loop ([i n]) (if (and (fx> i start) (char-whitespace? (string-ref s (fx- i 1)))) (loop (fx- i 1)) i))])
    (substring s start end)))

(define (%split s c)
  (let loop ([start 0] [i 0] [parts '()])
    (cond
      [(fx= i (string-length s)) (reverse (cons (substring s start i) parts))]
      [(char=? (string-ref s i) c) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) parts))]
      [else (loop start (fx+ i 1) parts)])))

(define (%join strings separator)
  (if (null? strings)
      ""
      (apply string-append (car strings) (map (lambda (s) (string-append separator s)) (cdr strings)))))

(define (%lines s)
  (let loop ([start 0] [i 0] [lines '()])
    (define (line end)
      (if (and (fx> end start) (char=? (string-ref s (fx- end 1)) #\return)) (substring s start (fx- end 1)) (substring s start end)))
    (cond
      [(fx= i (string-length s)) (reverse (if (fx= start i) lines (cons (line i) lines)))]
      [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (line i) lines))]
      [else (loop start (fx+ i 1) lines)])))

(%restore!)
