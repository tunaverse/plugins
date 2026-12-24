#!tuna
(plugin (mail accounts))
(import (mail store) (mail servers) (mail imap) (mail sign-in) (mail disk) (mail drives) (mail on-thread) (mail refresher) (mail cleanup)
        (processes) (saved) (tables) (hooks) (files) (plugins)
        (only (host) host-real-path) (only (mail html) clean-text))

(define %self (current-owner))

(define settings-folder (string-append (plugins:data-folder) "/mail/accounts"))

(define mbsync-file (string-append settings-folder "/mbsyncrc"))

(define %msmtp-file (string-append settings-folder "/msmtprc"))

(define %notmuch-file (string-append settings-folder "/notmuch-config"))

(define %passwords-folder (string-append settings-folder "/passwords"))

(define (%password-file address) (string-append %passwords-folder "/" address))

(hooks:define-hook changing "Called with no arguments before an account or the mail folder is changed. An entry may pause until what reads or writes there has ended; mail/accounts:changing? then keeps it from starting again.")

(hooks:define-hook password-kept "Called with an account's address after a password for it was kept, which both its servers took.")

(hooks:define-hook changed "Called with no arguments after an account was added, changed or removed, or the mail folder moved or left where it was. An entry must not wait for a change of the mailbox.")

;;; An account added on the screen

;; roles and all-mail name folders as the server writes them, which isync
;; 1.5 decodes and 1.4 does not. expected is the number of messages the
;; server held when the account was added, 0 when it did not say, until all
;; have been fetched.
(define-record-type (%added %make-added added?)
  (sealed #t)
  (fields address name others receiving sending two-way? roles all-mail expected))

(define (%check-added who v) (unless (added? v) (assertion-violation who "not an account added on the screen" v)))

(define (address a) (%check-added 'mail/accounts:address a) (%added-address a))
(define (name a) (%check-added 'mail/accounts:name a) (%added-name a))
(define (other-addresses a) (%check-added 'mail/accounts:other-addresses a) (%added-others a))
(define (receiving a) (%check-added 'mail/accounts:receiving a) (%added-receiving a))
(define (sending a) (%check-added 'mail/accounts:sending a) (%added-sending a))
(define (two-way? a) (%check-added 'mail/accounts:two-way? a) (%added-two-way? a))
(define (expected a) (%check-added 'mail/accounts:expected a) (%added-expected a))

(define (%split s separator)
  (let loop ([i 0] [start 0] [parts '()])
    (cond
      [(fx= i (string-length s)) (reverse (cons (substring s start i) parts))]
      [(char=? (string-ref s i) separator) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) parts))]
      [else (loop (fx+ i 1) start parts)])))

(define (%local-character? c)
  (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (memv c '(#\. #\_ #\% #\+ #\-))))

;; The address names a folder and a file, and stands in the files of three
;; programs, each with quoting of its own.
(define (%address? v)
  (and (string? v)
       (let ([parts (%split v #\@)])
         (and (fx= (length parts) 2) (fx< 0 (string-length (car parts)) 65) (for-all %local-character? (string->list (car parts)))
              (host-name? (cadr parts))))))

(define (read-address text owner)
  (unless (string? text) (assertion-violation 'mail/accounts:read-address "not a string" text))
  (unless (or (not owner) (added? owner)) (assertion-violation 'mail/accounts:read-address "not an account added on the screen or #f" owner))
  (let* ([text (clean-text text)] [parts (%split text #\@)]
         [address (if (fx= (length parts) 2) (string-append (car parts) "@" (string-downcase (cadr parts))) text)])
    (cond
      [(string=? text "") (values #f "An address is needed")]
      [(not (%address? address)) (values #f (string-append text " is not an address: letters a to z, digits and ._%+- around one @"))]
      [(or (exists (lambda (account) (exists (lambda (own) (string-ci=? own address)) (mail/store:account-addresses account))) (mail/store:written-accounts))
           (exists (lambda (a) (and (not (and owner (string=? (%added-address a) (%added-address owner)))) (%has-address? a address))) (all)))
       (values #f (string-append "An account has " address " already"))]
      [else (values address #f)])))

(define (domain address) (cadr (%split address #\@)))

(define (%has-address? a address) (exists (lambda (own) (string-ci=? own address)) (cons (%added-address a) (%added-others a))))

(define (make address name receiving sending two-way? mailbox)
  (define who 'mail/accounts:make)
  (unless (%address? address) (assertion-violation who "not an address" address))
  (unless (string? name) (assertion-violation who "not a name" name))
  (for-each (lambda (s) (unless (%usable-server? s) (assertion-violation who "not a server with a user name" s))) (list receiving sending))
  (%make-added address (clean-text name) '() receiving sending (and two-way? #t) (mail/sign-in:mailbox-roles mailbox)
    (mail/sign-in:mailbox-all-mail mailbox) (or (mail/sign-in:mailbox-messages mailbox) 0)))

(define (%usable-server? v)
  (and (server? v) (host-name? (server-host v)) (memq (server-security v) '(tls starttls)) (fixnum? (server-port v)) (fx<= 1 (server-port v) 65535)
       (or (memq (server-user v) '(whole local-part)) (user-name? (server-user v))) #t))

(define-syntax %with
  (lambda (x)
    (define names '(address name others receiving sending two-way? roles all-mail expected))
    (syntax-case x ()
      [(k a [field value] ...)
       (for-all (lambda (name) (memq name names)) (syntax->datum #'(field ...)))
       (let ([given (map cons (syntax->datum #'(field ...)) #'(value ...))])
         (with-syntax ([(new ...)
                        (map (lambda (name)
                               (cond
                                 [(assq name given) => cdr]
                                 [else #`(#,(datum->syntax #'k (string->symbol (format "%added-~a" name))) old)]))
                             names)])
           #'(let ([old a]) (%make-added new ...))))])))

(define (with-name a name) (%check-added 'mail/accounts:with-name a) (%with a [name (clean-text name)]))
(define (with-other-addresses a others) (%check-added 'mail/accounts:with-other-addresses a) (%with a [others others]))
(define (with-two-way a two-way?) (%check-added 'mail/accounts:with-two-way a) (%with a [two-way? (and two-way? #t)]))
(define (with-servers a receiving sending mailbox)
  (%check-added 'mail/accounts:with-servers a)
  (%with a [receiving receiving] [sending sending] [roles (mail/sign-in:mailbox-roles mailbox)] [all-mail (mail/sign-in:mailbox-all-mail mailbox)]))

;;; Kept across restarts

(define (%server->datum s) (list (server-host s) (server-port s) (server-security s) (server-user s)))

(define (%datum->server d) (apply make-server d))

(define (%added->datum a)
  (list (cons 'address (%added-address a)) (cons 'name (%added-name a)) (cons 'others (%added-others a))
        (cons 'receiving (%server->datum (%added-receiving a))) (cons 'sending (%server->datum (%added-sending a)))
        (cons 'two-way? (%added-two-way? a)) (cons 'roles (%added-roles a)) (cons 'all-mail (%added-all-mail a))
        (cons 'expected (%added-expected a))))

(define (%datum->added d)
  (let ([get (lambda (name) (cdr (assq name d)))])
    (%make-added (get 'address) (get 'name) (get 'others) (%datum->server (get 'receiving)) (%datum->server (get 'sending))
      (get 'two-way?) (get 'roles) (get 'all-mail) (get 'expected))))

(define (%usable? a)
  (and (added? a) (%address? (%added-address a)) (string? (%added-name a)) (for-all %address? (%added-others a))
       (%usable-server? (%added-receiving a)) (%usable-server? (%added-sending a))
       (for-all pair? (%added-roles a)) (or (not (%added-expected a)) (integer? (%added-expected a)))))

(saved:define-saved all '() (lambda (v) (and (list? v) (for-all %usable? v)))
  (lambda (v) (map %added->datum v)) (lambda (d) (map %datum->added d)))

(saved:define-saved %folder #f (lambda (v) (or (not v) (string? v)))
  (lambda (v) (and v (files:portable-path v))) (lambda (d) (and d (files:expanded-path d))))

(saved:define-saved %decodes-names? #t boolean?)

;;; Beside the accounts of init.ss

;; An account of init.ss wins over one added here with an address of its.
(define (set-aside? a)
  (%check-added 'mail/accounts:set-aside? a)
  (or (memq (tables:ref mail/store:accounts (%added-address a)) (mail/store:written-accounts))
      (exists (lambda (account) (shares-address? a account)) (mail/store:written-accounts))))

(define (shares-address? a account)
  (%check-added 'mail/accounts:shares-address? a)
  (exists (lambda (address) (%has-address? a address)) (mail/store:account-addresses account)))

(define (in-use) (remp set-aside? (all)))

(define (%local-folder folder) (if (%decodes-names?) (utf7->string folder) folder))

(define (%store-account a)
  (mail/store:make-account (%added-address a) (cons (%added-address a) (%added-others a))
    (and (not (string=? (%added-name a) "")) (%added-name a))
    (map (lambda (role) (cons (car role) (if (string? (cdr role)) (%local-folder (cdr role)) (cdr role)))) (%added-roles a))
    settings-folder))

(define %registered '())

;; Taken out and put in again, they stand below those of init.ss, whose
;; first account writes a new message. The files of the last start serve
;; what reads mail before this one has written its own.
(define (%register!)
  (call-as-owner %self
    (lambda ()
      (for-each (lambda (address) (tables:remove! mail/store:accounts address)) %registered)
      (let ([used (in-use)])
        (set! %registered (map %added-address used))
        (for-each (lambda (a) (tables:set! mail/store:accounts (%added-address a) (%store-account a))) used)
        (when (and (pair? used) (file-exists? %notmuch-file))
          (mail/store:use-configuration! %notmuch-file missing-folder))))))

(define (account a)
  (%check-added 'mail/accounts:account a)
  (tables:ref mail/store:accounts (%added-address a)))

;;; The mail folder

;; The user's notmuch has one database too, and what it holds is where
;; init.ss's accounts are.
(define %users-root #f)

(define (%read-users-root!)
  (set! %users-root
    (and (pair? (mail/store:written-accounts)) (processes:program-path (mail/store:notmuch-program))
         (exists
           (lambda (name)
             (let-values ([(status output errors)
                           (processes:run (mail/store:notmuch-program) (list "config" "get" name) #f (processes:options [separate-stderr #t]))])
               (let ([root (clean-text (utf8->string output) 5000)]) (and (eqv? status 0) (not (string=? root "")) root))))
           '("database.mail_root" "database.path")))))

(define (users-folder?) (and %users-root #t))

(define (folder) (or %users-root (%folder)))

(define (folder-of a)
  (%check-added 'mail/accounts:folder-of a)
  (string-append (folder) "/" (%added-address a)))

;; A drive that is not connected takes every account's folder, and only the
;; one of them all is then worth naming.
(define (missing-folder)
  (let* ([root (folder)] [used (in-use)] [gone (remp (lambda (a) (file-directory? (folder-of a))) used)])
    (cond
      [(or (null? used) (not root)) #f]
      [(or (not (file-directory? root)) (fx= (length gone) (length used))) root]
      [(pair? gone) (folder-of (car gone))]
      [else #f])))

(define (files-here a)
  (%check-added 'mail/accounts:files-here a)
  (let ([folder (folder-of a)])
    (mail/on-thread:call
      (lambda ()
        (let count ([path folder])
          (guard (c [(i/o-error? c) 0])
            (fold-left
              (lambda (n name)
                (let ([inner (string-append path "/" name)])
                  (cond
                    [(member name '("cur" "new")) (fx+ n (length (directory-list inner)))]
                    [(or (string=? name "tmp") (not (file-directory? inner #f))) n]
                    [else (fx+ n (count inner))])))
              0 (directory-list path))))))))

(define (bytes-here path)
  (let-values ([(status output errors) (processes:run "du" (list "-sk" path) #f (processes:options [separate-stderr #t]))])
    (let ([kilobytes (string->number (car (%split (car (%split (utf8->string output) #\newline)) #\tab)))]) (* 1024 (or kilobytes 0)))))

;;; The files of the three programs

(define (%shell-word s)
  (let-values ([(out done) (open-string-output-port)])
    (put-char out #\')
    (string-for-each (lambda (c) (if (char=? c #\') (put-string out "'\\''") (put-char out c))) s)
    (put-char out #\')
    (done)))

(define (%mbsync-word s)
  (let-values ([(out done) (open-string-output-port)])
    (put-char out #\")
    (string-for-each (lambda (c) (when (memv c '(#\" #\\)) (put-char out #\\)) (put-char out c)) s)
    (put-char out #\")
    (done)))

(define (%password-command a) (string-append "cat " (%shell-word (%password-file (%added-address a)))))

(define (%folder-role a role) (let ([entry (assq role (%added-roles a))]) (and entry (string? (cdr entry)) (cdr entry))))

(define (inbox-channel a) (%check-added 'mail/accounts:inbox-channel a) (string-append "inbox-" (%added-address a)))
(define (folders-channel a) (%check-added 'mail/accounts:folders-channel a) (string-append "folders-" (%added-address a)))

(define (%patterns a)
  (if (%added-all-mail a)
      (map (lambda (folder) (%mbsync-word (%local-folder folder)))
           (append (filter values (map (lambda (role) (%folder-role a role)) '(drafts trash spam))) (list (%added-all-mail a))))
      '("*" "!INBOX")))

;; isync 1.5 calls TLSType what 1.4 calls SSLType, and each refuses or
;; complains of the other's.
(define (%mbsync-text accounts)
  (let ([tls (if (%decodes-names?) "TLSType" "SSLType")])
    (define (account-lines a)
      (let ([address (%added-address a)] [server (%added-receiving a)] [here (folder-of a)] [two-way? (%added-two-way? a)])
        (define (channel name patterns)
          (let ([sides (if two-way? "Both" "Near")])
            (format "Channel ~a\nFar :~a-server:\nNear :~a-here:\nPatterns~{ ~a~}\nSync ~a\nCreate ~a\nExpunge ~a\nRemove Near\n\n"
              name address address patterns (if two-way? "All" "Pull") sides sides)))
        (string-append
          (format "IMAPAccount ~a\nHost ~a\nPort ~a\nUser ~a\nPassCmd ~a\n~a IMAPS\n\n" address (server-host server) (server-port server)
            (%mbsync-word (server-login server address)) (%mbsync-word (%password-command a)) tls)
          (format "IMAPStore ~a-server\nAccount ~a\n\n" address address)
          (format "MaildirStore ~a-here\nPath ~a\nInbox ~a\nSubFolders Verbatim\n\n" address (%mbsync-word (string-append here "/"))
            (%mbsync-word (string-append here "/INBOX")))
          (channel (inbox-channel a) '("INBOX"))
          (channel (folders-channel a) (%patterns a)))))
    (apply string-append "CopyArrivalDate yes\nSyncState *\n\n" (map account-lines accounts))))

;; msmtp sends through the first account whose from is the address written
;; from. It reads no escape in a line's value, and only takes off the quotes
;; around it.
(define (%msmtp-text accounts)
  (apply string-append "defaults\nauth on\ntls on\n"
    (map (lambda (a)
           (let ([server (%added-sending a)])
             (apply string-append
               (map (lambda (address)
                      (format "\naccount ~a\nhost ~a\nport ~a\ntls_starttls ~a\nfrom ~a\nuser \"~a\"\npasswordeval \"~a\"\n" address (server-host server)
                        (server-port server) (if (eq? (server-security server) 'starttls) "on" "off") address
                        (server-login server (%added-address a)) (%password-command a)))
                    (cons (%added-address a) (%added-others a))))))
         accounts)))

(define %unindexed '(".mbsyncstate" ".mbsyncstate.journal" ".mbsyncstate.new" ".mbsyncstate.lock" ".uidvalidity"))

(define %leaving ".tuna-leaving")
(define %arriving ".tuna-arriving")

(define (%notmuch! file . arguments)
  (let-values ([(status output errors)
                (processes:run (mail/store:notmuch-program) arguments #f
                  (processes:options [separate-stderr #t] [environment (list (cons "NOTMUCH_CONFIG" file))]))])
    (unless (eqv? status 0) (error 'mail/accounts (clean-text (utf8->string errors))))))

(define (%notmuch-get file name)
  (let-values ([(status output errors)
                (processes:run (mail/store:notmuch-program) (list "config" "get" name) #f
                  (processes:options [separate-stderr #t] [environment (list (cons "NOTMUCH_CONFIG" file))]))])
    (filter (lambda (line) (not (string=? line ""))) (%split (utf8->string output) #\newline))))

(define (%union a b) (append a (remp (lambda (v) (member v a)) b)))

;; Made beside the one in use and put in its place whole, since a list can
;; be read meanwhile.
(define (%write-notmuch-file! accounts)
  (let* ([made (string-append %notmuch-file ".new")] [set (lambda (name . values) (apply %notmuch! made "config" "set" name values))]
         [addresses (apply append (map (lambda (a) (cons (%added-address a) (%added-others a))) accounts))]
         [users (and (users-folder?) (mail/store:configuration-file))]
         [start (if users (mail/on-thread:call (lambda () (call-with-port (open-file-input-port users) get-bytevector-all))) #vu8())])
    (mail/on-thread:call (lambda () (mail/disk:write-file! made (if (eof-object? start) #vu8() start))))
    (cond
      [users
       (apply set "user.other_email" (%union (%notmuch-get made "user.other_email") addresses))
       (apply set "new.ignore" (%union (%notmuch-get made "new.ignore") (append %unindexed (list %leaving %arriving))))]
      [else
       (set "database.path" (folder))
       (set "user.name" (%added-name (car accounts)))
       (set "user.primary_email" (car addresses))
       (apply set "user.other_email" (cdr addresses))
       (set "new.tags" "unread")
       (apply set "new.ignore" (append %unindexed (list %leaving %arriving)))
       (set "search.exclude_tags" "deleted" "spam")
       (set "maildir.synchronize_flags" "true")])
    (rename-file made %notmuch-file)))

(define (%read-isync-version)
  (guard (c [(error? c) ""])
    (if (processes:program-path "mbsync")
        (let-values ([(status output errors) (processes:run "mbsync" '("--version") #f (processes:options [separate-stderr #t]))])
          (clean-text (utf8->string output)))
        "")))

(define %isync-version "")

(define (isync-problem)
  (and (string=? %isync-version "isync 1.5.0")
       "isync 1.5.0 leaves out the inbox; install 1.5.1 or later"))

(define (%starts-with? s start)
  (and (fx>= (string-length s) (string-length start)) (string=? start (substring s 0 (string-length start)))))

;; mail/disk:write-file! writes to NAME.PROCESS.THREAD.new.
(define (%half-written? name)
  (let ([parts (reverse (%split name #\.))] [number? (lambda (s) (for-all char-numeric? (string->list s)))])
    (and (fx> (length parts) 3) (string=? (car parts) "new") (number? (cadr parts)) (number? (caddr parts)))))

;; What a crash left of a password being written, and of mail being
;; deleted. A password of an account that is not known here may be another
;; Tuna's.
(define (%tidy!)
  (when (file-directory? %passwords-folder)
    (for-each
      (lambda (name) (when (%half-written? name) (delete-file (string-append %passwords-folder "/" name) #f)))
      (directory-list %passwords-folder)))
  (when (and (pair? (in-use)) (not (missing-folder)))
    (let ([leaving (string-append (folder) "/" %leaving)])
      (guard (c [(i/o-error? c) (report c)])
        (mail/on-thread:call (lambda () (when (file-directory? leaving #f) (mail/disk:delete-tree! leaving))))))))

(define (%write-files!)
  (%read-users-root!)
  (let ([version (%read-isync-version)])
    (set! %isync-version version)
    (unless (string=? version "")
      (let ([decodes? (not (%starts-with? version "isync 1.4"))])
        (unless (eq? decodes? (%decodes-names?)) (saved:set! %decodes-names? decodes?)))))
  (%register!)
  (let ([used (in-use)])
    (cond
      [(null? used)
       (mail/store:use-configuration! #f (lambda () #f))
       (for-each (lambda (file) (delete-file file #f)) (list mbsync-file %msmtp-file %notmuch-file))]
      [else
       (mail/on-thread:call
         (lambda ()
           (mail/disk:make-folder! settings-folder)
           (chmod settings-folder #o700)
           (mail/disk:write-file! mbsync-file (string->utf8 (%mbsync-text used)))
           (mail/disk:write-file! %msmtp-file (string->utf8 (%msmtp-text used)))))
       (%write-notmuch-file! used)
       (mail/store:use-configuration! %notmuch-file missing-folder)]))
  (unless %prepared? (%tidy!)))

(define %writer (mail/refresher:make %self %write-files!))

(define (prepare!)
  (mail/refresher:refresh! %writer)
  (set! %prepared? #t))

(define %prepared? #f)

(define (prepared!) (unless %prepared? (prepare!)))

;;; Changing them

(define %changes 0)

(define (changing?) (fx> %changes 0))

(define (%while-changing thunk)
  (let ([counted? #f])
    (define (end!) (when counted? (set! counted? #f) (set! %changes (fx- %changes 1))))
    (set! %changes (fx+ %changes 1))
    (set! counted? #t)
    (mail/cleanup:after (lambda () (changing) (thunk)) end!)))

;; What is done for the answers given runs in a task of its own, where no
;; quit lands: one ends only the wait here, and the work as well while
;; undoable? says that nothing has been changed yet.
(define %finishing
  (case-lambda
    [(thunk) (%finishing thunk (lambda () #f))]
    [(thunk undoable?)
     (let ([task (call-as-owner %self
                   (lambda ()
                     (spawn-task
                       (lambda (restore)
                         (guard (c [(not (cancelled? c)) (lambda () (raise c))])
                           (%telling-of-the-end (lambda () (%while-changing thunk)))
                           void)))))])
       (mail/cleanup:after
         (lambda ()
           (let-values ([(how detail) (join-task task)])
             (if (eq? how 'returned) ((car detail)) (raise (make-cancelled how)))))
         (lambda () (when (and (undoable?) (not (eq? (task-state task) 'done))) (cancel-task task)))))]))

;; Fetching stopped for the change, so it is told of one that failed too.
(define (%telling-of-the-end thunk)
  (let ([told? #f])
    (mail/cleanup:after
      (lambda ()
        (thunk)
        (set! told? #t)
        (changed))
      (lambda ()
        (unless told?
          (set! told? #t)
          (spawn-task (lambda (restore) (changed))))))))

(define (%save-password! address password)
  (mail/on-thread:call
    (lambda ()
      (mail/disk:make-folder! %passwords-folder)
      (chmod %passwords-folder #o700)
      (mail/disk:write-file! (%password-file address) (string->utf8 password)))))

(define (%put! a)
  (let ([others (remp (lambda (o) (string=? (%added-address o) (%added-address a))) (all))])
    (saved:set! all
      (if (fx= (length others) (length (all)))
          (append others (list a))
          (map (lambda (o) (if (string=? (%added-address o) (%added-address a)) a o)) (all))))))

;; A server with no archive folder gets one from the fetch that finds it
;; here. Where the others are inside the inbox, the server may take none
;; beside it.
(define (%make-archive! a)
  (let* ([folders (filter string? (map cdr (%added-roles a)))] [inside? (lambda (f) (%starts-with? f "INBOX/"))]
         [archive (if (and (pair? folders) (for-all inside? folders)) "INBOX/Archive" "Archive")])
    (mail/on-thread:call
      (lambda () (for-each (lambda (sub) (mail/disk:make-folder! (format "~a/~a/~a" (folder-of a) archive sub))) '("cur" "new" "tmp"))))
    (%with a [roles (cons (cons 'archive archive) (%added-roles a))])))

(define (%with-archive a)
  (if (and (%added-two-way? a) (not (assq 'archive (%added-roles a)))) (%make-archive! a) a))

(define (add! a password in-folder)
  (%check-added 'mail/accounts:add! a)
  (unless (or (users-folder?) (string? in-folder)) (assertion-violation 'mail/accounts:add! "not a folder" in-folder))
  (%finishing
    (lambda ()
      (define folder-before (%folder))
      (unless (users-folder?) (saved:set! %folder in-folder))
      (guard (c [(error? c)
                 (delete-file (%password-file (%added-address a)) #f)
                 (delete-directory (folder-of a) #f)
                 (saved:set! %folder folder-before)
                 (raise c)])
        (mail/on-thread:call (lambda () (mail/disk:make-folder! (folder-of a))))
        (let ([a (%with-archive a)])
          (%save-password! (%added-address a) password)
          (%put! a)))
      (password-kept (%added-address a))
      (prepare!))))

(define (change! a password)
  (%check-added 'mail/accounts:change! a)
  (%finishing
    (lambda ()
      (when password
        (%save-password! (%added-address a) password)
        (password-kept (%added-address a)))
      (%put! (if (missing-folder) a (%with-archive a)))
      (prepare!))))

;; What a server that is signed in to for the account with ADDRESS is told,
;; which nothing it says may show. An account of init.ss has none here.
(define (secrets address)
  (unless (string? address) (assertion-violation 'mail/accounts:secrets "not an address" address))
  (let* ([a (find (lambda (a) (string=? address (%added-address a))) (all))]
         [bytes (and a
                     (guard (c [(i/o-error? c) #f])
                       (mail/on-thread:call (lambda () (call-with-port (open-file-input-port (%password-file address)) get-bytevector-all)))))])
    (if (bytevector? bytes)
        (mail/sign-in:secrets (utf8->string bytes) (map (lambda (server) (server-login server address)) (list (%added-receiving a) (%added-sending a))))
        '())))

(define (note-fetched! a)
  (%check-added 'mail/accounts:note-fetched! a)
  (let ([now (find (lambda (o) (string=? (%added-address o) (%added-address a))) (all))])
    (when (and now (%added-expected now)) (%put! (%with now [expected #f])))))

;; The password, the account and mbsync's file go first, and the mail leaves
;; its folder's name at once: a Tuna that ends here finds no account, or one
;; whose folder is missing, and never a part of its mail to match the server
;; to.
(define (remove! a delete-mail?)
  (%check-added 'mail/accounts:remove! a)
  (%finishing
    (lambda ()
      (let* ([root (folder)] [here (folder-of a)] [leaving (string-append root "/" %leaving)] [there? (file-directory? here)])
        (delete-file (%password-file (%added-address a)) #f)
        (saved:set! all (remp (lambda (o) (string=? (%added-address o) (%added-address a))) (all)))
        (prepare!)
        (when (and delete-mail? there?)
          (mail/store:alone
            (lambda ()
              (mail/on-thread:call
                (lambda ()
                  (when (file-directory? leaving #f) (mail/disk:delete-tree! leaving))
                  (mkdir leaving #o700)
                  (rename-file here (string-append leaving "/" (%added-address a)))
                  (mail/disk:sync-folder! root)
                  (mail/disk:delete-tree! leaving)))))
          (when (and (null? (in-use)) (not (users-folder?))) (%forget-deleted-mail! a root)))))))

;; notmuch's index holds the words of every message, and with the last
;; account Tuna's notmuch file has gone.
(define (%forget-deleted-mail! a root)
  (mail/store:alone
    (lambda ()
      (if (mail/on-thread:call (lambda () (%holds-maildir? root 2)))
          (begin
            (%write-notmuch-file! (list a))
            (%notmuch! %notmuch-file "new" "--no-hooks")
            (delete-file %notmuch-file #f))
          (mail/on-thread:call
            (lambda ()
              (let ([index (string-append root "/.notmuch")]) (when (file-directory? index #f) (mail/disk:delete-tree! index)))
              (delete-directory root #f)))))))

;;; What making an account two-way would send

(define (%number-after s part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (cond
        [(fx> (fx+ i n) (string-length s)) #f]
        [(string=? part (substring s i (fx+ i n)))
         (let digits ([j (fx+ i n)])
           (if (and (fx< j (string-length s)) (char-numeric? (string-ref s j)))
               (digits (fx+ j 1))
               (string->number (substring s (fx+ i n) j))))]
        [else (loop (fx+ i 1))]))))

(define (pending-changes a)
  (%check-added 'mail/accounts:pending-changes a)
  (let ([file (string-append mbsync-file ".two-way")])
    (define (count)
      (mail/on-thread:call (lambda () (mail/disk:write-file! file (string->utf8 (%mbsync-text (list (with-two-way a #t)))))))
      (let*-values ([(status output errors)
                     (processes:run "mbsync" (list "--dry-run" "-c" file (inbox-channel a) (folders-channel a)) #f (processes:options [separate-stderr #t]))]
                    [(summary) (find (lambda (line) (%starts-with? line "Channels: ")) (reverse (%split (utf8->string output) #\newline)))]
                    [(added) (and summary (%number-after summary "Far: +"))])
        (if (and (eqv? status 0) added)
            (let ([words (remp (lambda (w) (string=? w "")) (%split summary #\space))])
              (let ([far (cdr (member "Far:" words))])
                (values added (%number-after (cadddr far) "-") (%number-after (cadr far) "*"))))
            (values #f #f #f))))
    (if (%decodes-names?)
        (mail/cleanup:after count (lambda () (delete-file file #f)))
        (values #f #f #f))))

;;; Moving the mail folder

(define %passed-over '("lost+found" ".DS_Store" ".tuna-arriving"))

(define (%entries path) (if (file-directory? path) (remp (lambda (name) (member name %passed-over)) (directory-list path)) '()))

(define (%holds-maildir? path deep)
  (exists
    (lambda (name)
      (let ([inner (string-append path "/" name)])
        (and (file-directory? inner)
             (or (file-directory? (string-append inner "/cur")) (and (fx> deep 0) (%holds-maildir? inner (fx- deep 1)))))))
    (%entries path)))

(define (contents path)
  (unless (string? path) (assertion-violation 'mail/accounts:contents "not a path" path))
  (mail/on-thread:call
    (lambda ()
      (guard (c [(i/o-error? c) 'unreadable])
        (cond
          [(and (file-exists? path) (not (file-directory? path))) 'other]
          [(null? (%entries path)) 'free]
          [(or (member ".notmuch" (%entries path)) (%holds-maildir? path 2)) 'mail]
          [else 'other])))))

;; A fetch needs as much on the mail folder's drive.
(define least-room 500000000)

(define (%within? path folder) (or (string=? path folder) (%starts-with? path (string-append folder "/"))))

(define (%tree path)
  (list-sort string<?
    (let walk ([path path] [prefix ""] [names (%entries path)])
      (fold-left
        (lambda (found name)
          (let ([inner (string-append path "/" name)] [relative (string-append prefix name)])
            (cons relative (if (file-directory? inner #f) (append (walk inner (string-append relative "/") (directory-list inner)) found) found))))
        '() names))))

(define (%short path) (files:abbreviated-path path))

(define (%turn-to! to)
  (saved:set! %folder to)
  (prepare!))

;; The path with its links followed, for one that is not there too.
(define (%real path)
  (or (host-real-path path)
      (let ([parent (%real (path-parent path))]) (string-append (if (string=? parent "/") "" parent) "/" (path-last path)))))

;; A folder that is a link is moved as what the link leads to, since the
;; link itself can be to a place beside it, and leads nowhere then.
(define (%rename-folder! from to)
  (mail/on-thread:call
    (lambda ()
      (let ([arriving (string-append to "/" %arriving)]) (when (file-directory? arriving #f) (mail/disk:delete-tree! arriving)))
      (mail/disk:make-folder! (path-parent to))
      (guard (c [(i/o-error? c) #f])
        (rename-file (%real from) to)
        (when (file-symbolic-link? from) (delete-file from #f))
        (mail/disk:sync-folder! (path-parent to))
        #t))))

(define (%run! program . arguments)
  (let-values ([(status output errors) (processes:run program arguments #f (processes:options [separate-stderr #t]))])
    (unless (eqv? status 0)
      (error 'mail/accounts:move! (let ([said (clean-text (utf8->string errors))]) (if (string=? said "") (processes:status-text status) said))))))

;; The copy stands under a name that is no account's until it is whole and
;; on the disk, since a part of an account's mail beside its sync state
;; would have a fetch delete the rest from the server. What a stop leaves of
;; it goes at the next move there.
(define (%copy-into! from arriving)
  (define (clear!) (mail/on-thread:call (lambda () (when (file-directory? arriving #f) (mail/disk:delete-tree! arriving)))))
  (clear!)
  (guard (c [#t (clear!) (raise c)])
    (mail/on-thread:call (lambda () (mail/disk:make-folder! arriving)))
    (apply %run! "cp" "-pPR"
      (append (map (lambda (name) (string-append from "/" name)) (mail/on-thread:call (lambda () (%entries from)))) (list arriving)))
    (%run! "sync")))

(define (%settle-copy! from to arriving)
  (mail/on-thread:call
    (lambda ()
      (unless (equal? (%tree from) (%tree arriving))
        (mail/disk:delete-tree! arriving)
        (error 'mail/accounts:move! "The mail changed while it was copied, so it stays where it was"))
      (for-each (lambda (name) (rename-file (string-append arriving "/" name) (string-append to "/" name))) (directory-list arriving))
      (delete-directory arriving #f)
      (mail/disk:sync-folder! to))))

;; Every account's folder leaves its name before any mail is deleted, so a
;; Tuna that ends here and starts with the old folder finds its accounts
;; missing, not in part.
(define (%delete-old! from)
  (mail/on-thread:call
    (lambda ()
      (let ([leaving (string-append from "/" %leaving)])
        (unless (file-directory? leaving #f) (mkdir leaving #o700))
        (for-each
          (lambda (name) (unless (string=? name %leaving) (rename-file (string-append from "/" name) (string-append leaving "/" name))))
          (%entries from))
        (mail/disk:sync-folder! from)
        (mail/disk:delete-tree! leaving)
        (delete-directory (%real from) #f)
        (when (file-symbolic-link? from) (delete-file from #f))))))

;; A quit ends the copying and leaves the mail where it is; once the copy
;; is whole nothing stops the move.
(define (move! to)
  (define who 'mail/accounts:move!)
  (unless (and (string? to) (path-absolute? to)) (assertion-violation who "not a path from the root" to))
  (when (users-folder?) (error who "init.ss names an account, so its notmuch configuration says where mail is"))
  (let ([from (folder)] [found (contents to)] [gone (missing-folder)] [real-to (mail/on-thread:call (lambda () (%real to)))])
    (cond
      [(string=? to from) (error who (format "The mail is in ~a already" (%short to)))]
      [gone
       (unless (for-all (lambda (a) (file-directory? (string-append to "/" (%added-address a)))) (in-use))
         (error who (format "~a does not hold the mail of these accounts" (%short to))))
       (%finishing (lambda () (%turn-to! to)))]
      [(eq? found 'mail) (error who (format "~a holds mail already" (%short to)))]
      [(eq? found 'other) (error who (format "~a is not empty" (%short to)))]
      [(eq? found 'unreadable) (error who (format "~a cannot be read" (%short to)))]
      [(let ([real-from (mail/on-thread:call (lambda () (%real from)))]) (or (%within? real-to real-from) (%within? real-from real-to))) (error who (format "One of ~a and ~a is inside the other" (%short from) (%short to)))]
      [else (%move! who from to)])))

(define (%move! who from to)
  (let ([undoable? #t] [arriving (string-append to "/" %arriving)])
    (define (settled!) (set! undoable? #f))
    (define (copy!)
      (let ([needed (+ (bytes-here from) least-room)])
        (when (< (mail/drives:room to) needed) (error who (format "There is no room for the mail on the drive of ~a" (%short to)))))
      (%copy-into! from arriving)
      (settled!)
      (%settle-copy! from to arriving)
      (%turn-to! to)
      (%delete-old! from))
    (%finishing
      (lambda ()
        (let ([same-drive? (mail/drives:same? from to)])
          (mail/store:alone
            (lambda ()
              (if (and same-drive? (begin (settled!) (%rename-folder! from to)))
                  (%turn-to! to)
                  (begin
                    (set! undoable? #t)
                    (copy!)))))))
      (lambda () undoable?))))

;;; At the start

(%register!)

(advice-add! plugins:configuration-loaded
  (lambda (next)
    (next)
    (unless (null? (all)) (call-as-owner %self (lambda () (spawn-task (lambda (restore) (prepare!))))))))
