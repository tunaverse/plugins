#!tuna
(plugin (mail store))
(import (processes) (jobs) (options) (hooks) (tables) (ask) (plugins) (json) (mail cleanup)
        (only (mail html) clean-text))

(define %self (current-owner))

(options:define-option notmuch-program "notmuch" string?
  "The notmuch program run, found on the PATH when it has no /.")

(tables:define-table accounts
  "Maps an account's name, a string, to the account mail/store:account makes.")

(hooks:define-hook changed
  "Called with no arguments after any change to the mailbox.")

(define-enumeration role (inbox sent drafts trash spam archive) %role-set)

(define (%role? v) (and (memq v (enum-set->list (enum-set-universe (%role-set)))) #t))

(define-condition-type &failed &error %make-failed failed-condition?)

(define-record-type (%account %make-account account?)
  (sealed #t)
  (fields maildir addresses from-name signature folders settings-folder))

(define %presets
  '((plain (inbox . "INBOX") (sent . "Sent") (drafts . "Drafts") (trash . "Trash") (spam . "Junk") (archive . "Archive"))
    (gmail (inbox . "INBOX") (sent . server) (drafts . "[Gmail]/Drafts") (trash . "[Gmail]/Trash") (spam . "[Gmail]/Spam")
           (archive . remove))))

(define (%make-checked-account maildir addresses from-name signature preset folders)
  (define who 'mail/store:account)
  (unless (and (string? maildir) (fx> (string-length maildir) 0) (not (char=? (string-ref maildir 0) #\/)))
    (assertion-violation who "not a folder relative to the mail root" maildir))
  (when (null? addresses)
    (assertion-violation who "an account needs an address"))
  (for-each
    (lambda (a)
      (unless (and (string? a) (%string-index a #\@))
        (assertion-violation who (format "not an address: ~a" a))))
    addresses)
  (unless (or (not from-name) (string? from-name))
    (assertion-violation who "not a name or #f" from-name))
  (unless (or (not signature) (string? signature))
    (assertion-violation who "not a signature or #f" signature))
  (for-each
    (lambda (folder)
      (unless (or (symbol? (cdr folder)) (and (string? (cdr folder)) (fx> (string-length (cdr folder)) 0)))
        (assertion-violation who (format "not a folder for ~a" (car folder)) (cdr folder))))
    folders)
  (%make-account (%without-final-slash maildir) addresses from-name signature
    (map (lambda (preset-folder) (or (assq (car preset-folder) folders) preset-folder))
         (cdr (assq preset %presets)))
    #f))

;; For an account the user did not write, whose programs read their
;; settings from files in settings-folder and not from the user's.
(define (make-account maildir addresses from-name folders settings-folder)
  (define who 'mail/store:make-account)
  (unless (string? settings-folder) (assertion-violation who "not a folder" settings-folder))
  (for-each (lambda (folder) (%check-role who (car folder))) folders)
  (let ([a (%make-checked-account maildir addresses from-name #f 'plain folders)])
    (%make-account (%account-maildir a) addresses from-name #f (%account-folders a) settings-folder)))

(define-syntax account
  (lambda (x)
    (define (fail message form) (syntax-violation 'mail/store:account message x form))
    (define (name-of clause)
      (syntax-case clause ()
        [(name . rest) (identifier? #'name) (syntax->datum #'name)]
        [_ (fail "not a clause" clause)]))
    (define (folder-clause clause seen)
      (syntax-case clause ()
        [(role-name value)
         (identifier? #'role-name)
         (let ([r (syntax->datum #'role-name)] [v (and (identifier? #'value) (syntax->datum #'value))])
           (unless (memq r '(inbox sent drafts trash spam archive))
             (fail "not a role" #'role-name))
           (when (memq r seen)
             (fail "role given twice" #'role-name))
           (cond
             [(eq? v 'server)
              (unless (eq? r 'sent) (fail "server is only for sent" clause))
              #''(sent . server)]
             [(eq? v 'remove)
              (unless (eq? r 'archive) (fail "remove is only for archive" clause))
              #''(archive . remove)]
             [else #`(cons '#,(datum->syntax #'role-name r) value)]))]
        [_ (fail "expected [role folder]" clause)]))
    (syntax-case x ()
      [(_ clause ...)
       (let loop ([clauses #'(clause ...)] [seen '()] [maildir #f] [addresses #f] [from-name #'#f] [signature #'#f]
                  [preset 'plain] [folders '()])
         (if (null? clauses)
             (begin
               (unless maildir (fail "missing clause maildir" #f))
               (unless addresses (fail "missing clause addresses" #f))
               #`(%make-checked-account #,maildir (list #,@addresses) #,from-name #,signature
                   '#,(datum->syntax #'here preset) (list #,@(reverse folders))))
             (let* ([c (car clauses)] [name (name-of c)])
               (when (memq name seen) (fail "clause given twice" c))
               (let ([seen (cons name seen)])
                 (case name
                   [(maildir)
                    (syntax-case c () [(_ e) (loop (cdr clauses) seen #'e addresses from-name signature preset folders)]
                      [_ (fail "expected [maildir folder]" c)])]
                   [(addresses)
                    (syntax-case c () [(_ e ...) (loop (cdr clauses) seen maildir #'(e ...) from-name signature preset folders)])]
                   [(from-name)
                    (syntax-case c () [(_ e) (loop (cdr clauses) seen maildir addresses #'e signature preset folders)]
                      [_ (fail "expected [from-name name]" c)])]
                   [(signature)
                    (syntax-case c () [(_ e) (loop (cdr clauses) seen maildir addresses from-name #'e preset folders)]
                      [_ (fail "expected [signature text]" c)])]
                   [(preset)
                    (syntax-case c ()
                      [(_ p) (and (identifier? #'p) (memq (syntax->datum #'p) '(gmail plain)))
                       (loop (cdr clauses) seen maildir addresses from-name signature (syntax->datum #'p) folders)]
                      [_ (fail "expected [preset gmail] or [preset plain]" c)])]
                   [(folders)
                    (syntax-case c ()
                      [(_ fc ...)
                       (let folder-loop ([fcs #'(fc ...)] [roles '()] [made folders])
                         (if (null? fcs)
                             (loop (cdr clauses) seen maildir addresses from-name signature preset made)
                             (folder-loop (cdr fcs) (cons (syntax->datum (syntax-case (car fcs) () [(r . _) #'r] [_ #f])) roles)
                                          (cons (folder-clause (car fcs) roles) made))))])]
                   [else (fail "unknown clause" c)])))))])))

(define (%check-account who v)
  (unless (account? v)
    (assertion-violation who "not an account" v)))

(define (%check-role who v)
  (unless (%role? v)
    (assertion-violation who "not a role" v)))

(define (account-maildir account)
  (%check-account 'mail/store:account-maildir account)
  (%account-maildir account))

(define (account-addresses account)
  (%check-account 'mail/store:account-addresses account)
  (%account-addresses account))

(define (account-from-name account)
  (%check-account 'mail/store:account-from-name account)
  (%account-from-name account))

(define (account-signature account)
  (%check-account 'mail/store:account-signature account)
  (%account-signature account))

(define (account-settings-folder account)
  (%check-account 'mail/store:account-settings-folder account)
  (%account-settings-folder account))

(define (account-folder account role)
  (%check-account 'mail/store:account-folder account)
  (%check-role 'mail/store:account-folder role)
  (cdr (assq role (%account-folders account))))

(define (%account-entries) (tables:entries accounts))

(define (%written-entries) (remp (lambda (e) (%account-settings-folder (cdr e))) (%account-entries)))

;; Those whose programs read the user's own files.
(define (written-accounts) (map cdr (%written-entries)))

(define (%account-name account)
  (let ([entry (find (lambda (e) (eq? (cdr e) account)) (%account-entries))])
    (if entry (car entry) (%account-maildir account))))

(define (%all-addresses)
  (apply append (map (lambda (e) (%account-addresses (cdr e))) (%account-entries))))

(define (account-for-address address)
  (unless (string? address)
    (assertion-violation 'mail/store:account-for-address "not a string" address))
  (let ([entry (find (lambda (e) (exists (lambda (a) (string-ci=? a address)) (%account-addresses (cdr e))))
                     (%account-entries))])
    (and entry (cdr entry))))

(define (%role-folder account role)
  (let ([f (cdr (assq role (%account-folders account)))])
    (and (string? f) (string-append (%account-maildir account) "/" f))))

(define (%no-account-error who)
  (error who "No mail account is defined; add one to mail/store:accounts"))

(define role-query
  (case-lambda
    [(role)
     (%check-role 'mail/store:role-query role)
     (let ([entries (%account-entries)])
       (when (null? entries) (%no-account-error 'mail/store:role-query))
       (%join (map (lambda (e) (%account-role-query (cdr e) role)) entries) " or "))]
    [(role account)
     (%check-role 'mail/store:role-query role)
     (%check-account 'mail/store:role-query account)
     (%account-role-query account role)]))

(define (%account-role-query a role)
  (let ([folder (cdr (assq role (%account-folders a)))]
        [maildir (%account-maildir a)]
        [outside (lambda (roles)
                   (apply string-append
                     (map (lambda (r)
                            (let ([f (%role-folder a r)])
                              (if f
                                  (string-append " and not "
                                    (if (memq r '(trash spam)) (%path-term (string-append f "/**")) (%folder-term f)))
                                  "")))
                          roles)))])
    (cond
      [(eq? folder 'server)
       (string-append "(" (%path-term (string-append maildir "/**")) " and ("
         (%join (map (lambda (address) (string-append "from:" (%infix-quoted address))) (%account-addresses a)) " or ")
         ")" (outside '(drafts trash spam)) ")")]
      [(eq? folder 'remove)
       (string-append "(" (%path-term (string-append maildir "/**")) (outside '(inbox drafts trash spam)) ")")]
      [(memq role '(trash spam)) (%path-term (string-append maildir "/" folder "/**"))]
      [else (%folder-term (string-append maildir "/" folder))])))

(define (%folder-term folder) (string-append "folder:" (%always-quoted folder)))

(define (%path-term path) (string-append "path:" (%always-quoted path)))

;; Xapian's boolean term quoting: a double quote inside is doubled.
(define (%always-quoted s)
  (string-append "\"" (%replace-all s "\"" "\"\"") "\""))

(define (%infix-quoted s)
  (if (exists (lambda (c) (or (char-whitespace? c) (memv c '(#\( #\) #\")))) (string->list s))
      (%always-quoted s)
      s))

(define (%failure-message error-output status)
  (let ([line (find (lambda (l) (and (not (string=? (%trim l) "")) (not (%starts-with? l "notmuch "))))
                    (%lines error-output))])
    (or line (format "notmuch ~a" (processes:status-text status)))))

(define (%failed message)
  (condition (%make-failed) (make-who-condition 'notmuch) (make-message-condition (clean-text message))))

;; Without it Xapian indexes and searches a run of Chinese, Japanese or
;; Korean text as one word.
(define %cjk '("XAPIAN_CJK_NGRAM" . "1"))

(define %own-configuration #f)

(define %missing-folder (lambda () #f))

(define (%environment)
  (if %own-configuration (list (cons "NOTMUCH_CONFIG" %own-configuration) %cjk) (list %cjk)))

;; notmuch new takes a folder that is not there, as on a drive that is not
;; connected, for one whose mail was all deleted, and makes an empty index
;; where the drive would be.
(define (use-configuration! file missing-folder)
  (define who 'mail/store:use-configuration!)
  (unless (or (not file) (string? file)) (assertion-violation who "not a file or #f" file))
  (unless (procedure? missing-folder) (assertion-violation who "not a procedure" missing-folder))
  (set! %own-configuration file)
  (set! %missing-folder missing-folder)
  (set! %settings #f))

(define (not-there-text folder) (format "The mail folder ~a is not there. Is its drive connected?" (%short-path folder)))

(define (%not-started program c)
  (%failed (if (and (processes:program-path program) (message-condition? c))
               (condition-message c)
               (format "could not start ~a" program))))

(define (%run arguments input)
  (let ([program (notmuch-program)])
    (guard (c [(error? c) (raise (%not-started program c))])
      (processes:run program arguments input
        (processes:options [separate-stderr #t] [environment (%environment)])))))

(define (%notmuch-within limit arguments)
  (let ([program (notmuch-program)] [process #f] [output '()] [errors '()] [size 0])
    ;; processes:start reports a program that cannot start as well as
    ;; telling of it.
    (unless (processes:program-path program) (raise (%failed (format "could not start ~a" program))))
    (let ([status
           (guard (c [(cancelled? c) (when process (processes:stop! process)) (raise c)])
             (suspend
               (lambda (resume)
                 (set! process
                   (processes:start program arguments
                     (lambda (bytes end)
                       (unless (or (eof-object? bytes) (> size limit))
                         (set! size end)
                         (if (> size limit)
                             (processes:stop! process)
                             (set! output (cons bytes output)))))
                     (lambda (status) (resume (lambda () status)))
                     (processes:options [environment (%environment)] [query-on-exit #f])
                     (lambda (bytes end) (unless (eof-object? bytes) (set! errors (cons bytes errors))))))
                 (processes:close-input! process))))])
      (cond
        [(> size limit) #f]
        [(eqv? status 0) (%bytes-join (reverse output))]
        [(condition? status) (raise (%not-started program status))]
        [else
         (let ([error-output (utf8->string (%bytes-join (reverse errors)))])
           (raise (%failed (%failure-message error-output status))))]))))

(define (%notmuch arguments input)
  (let-values ([(status out err) (%run arguments input)])
    (if (eqv? status 0)
        out
        (let ([error-output (utf8->string err)])
          (raise (%failed (%failure-message error-output status)))))))

;; notmuch reports a query its sexp parser's infix part refuses only as
;; "Syntax error in infix query", so the query alone is counted to learn
;; Xapian's reason.
(define (%reading-failure c queries)
  (if (and (failed-condition? c) (%contains? (condition-message c) "Syntax error in infix query"))
      (let ([reason (exists (lambda (q)
                              (let-values ([(status out err) (%run (list "count" "--" q) #f)])
                                (and (not (eqv? status 0)) (%failure-message (utf8->string err) status))))
                            queries)])
        (if reason (%failed reason) c))
      c))

;; notmuch's configuration, read once and again whenever the user's
;; configuration has loaded or the set-up is checked, since every reading
;; procedure needs the mail root and the sexp check. Without a
;; configuration file notmuch prints no setting and ends well, which is
;; not kept, so the file is seen as soon as it is made.
(define %settings #f)

(define (%read-settings!)
  (let ([pairs (%filter-map (lambda (line)
                             (let ([i (%string-index line #\=)])
                               (and i (cons (substring line 0 i) (substring line (fx+ i 1) (string-length line))))))
                           (%lines (utf8->string (%notmuch '("config" "list") #f))))])
    (set! %settings (and (assoc "database.path" pairs) pairs))
    pairs))

(define (%setting name)
  (let ([pair (assoc name (or %settings (%read-settings!)))])
    (and pair (cdr pair))))

(define %sexp-refusal
  "notmuch was built without sexp queries (notmuch config get built_with.sexp_queries), which mail needs")

(define (%require-notmuch!)
  (let ([refuse (lambda (message) (raise (%failed message)))])
    (cond
      [(not (%setting "database.path")) (refuse (%no-configuration))]
      [(not (equal? (%setting "built_with.sexp_queries") "true")) (refuse %sexp-refusal)])))

(define (%mail-root)
  (%without-final-slash (or (%setting "database.mail_root") (%setting "database.path") "")))

;; sfsexp's quoted string: a backslash escapes a double quote or itself.
;; Control characters become spaces, so a query stays on one line of a
;; batch.
(define (%sexp-string s)
  (let-values ([(out done) (open-string-output-port)])
    (put-char out #\")
    (string-for-each
      (lambda (c)
        (cond
          [(memv c '(#\" #\\)) (put-char out #\\) (put-char out c)]
          [(char<? c #\space) (put-char out #\space)]
          [else (put-char out c)]))
      s)
    (put-char out #\")
    (done)))

(define (%all-mail? query)
  (let ([q (%trim query)]) (or (string=? q "") (string=? q "*"))))

(define (%exclusion-terms)
  (apply append
    (map (lambda (e)
           (%filter-map (lambda (r) (let ([f (%role-folder (cdr e) r)]) (and f (format "(path ~a)" (%sexp-string (string-append f "/**"))))))
                       '(trash spam)))
         (%account-entries))))

(define (%visible term hidden?)
  (let ([terms (if hidden? '() (%exclusion-terms))])
    (cond
      [(null? terms) (or term "()")]
      [else
       (let ([not-part (format "(not (or ~a))" (%join terms " "))])
         (if term (format "(and ~a ~a)" term not-part) not-part))])))

(define (%reading-query query hidden?)
  (%visible (and (not (%all-mail? query)) (format "(infix ~a)" (%sexp-string (%trim query)))) hidden?))

(define (%exclude-argument hidden?) (if hidden? "--exclude=false" "--exclude=true"))

(define (%ids-sexp ids)
  (format "(id ~a)" (%join (map %sexp-string ids) " ")))

;; Linux refuses one argument over 128 KiB, so a list of ids goes in runs
;; well under it.
(define %id-run-bytes 65536)

(define (%id-bytes id) (fx+ 1 (bytevector-length (string->utf8 (%sexp-string id)))))

(define (%id-runs ids)
  (let loop ([ids ids] [run '()] [size 0] [runs '()])
    (cond
      [(null? ids) (reverse (if (null? run) runs (cons (reverse run) runs)))]
      [(and (pair? run) (fx> (fx+ size (%id-bytes (car ids))) %id-run-bytes))
       (loop ids '() 0 (cons (reverse run) runs))]
      [else (loop (cdr ids) (cons (car ids) run) (fx+ size (%id-bytes (car ids))) runs)])))

(define-record-type (%thread %make-thread thread?)
  (sealed #t)
  (fields id date matched total authors subject tags query matched-ids ids))

(define-record-type (%message %make-message message?)
  (sealed #t)
  (fields id date tags files parts too-large? headers))

(define-record-type (%part %make-part part?)
  (sealed #t)
  (fields id type file-name size disposition content-id text headers children))

(define (%check-message who v) (unless (message? v) (assertion-violation who "not a message" v)))
(define (%check-thread who v) (unless (thread? v) (assertion-violation who "not a thread" v)))
(define (%check-part who v) (unless (part? v) (assertion-violation who "not a part" v)))

(define (thread-id v) (%check-thread 'mail/store:thread-id v) (%thread-id v))
(define (thread-date v) (%check-thread 'mail/store:thread-date v) (%thread-date v))
(define (thread-matched v) (%check-thread 'mail/store:thread-matched v) (%thread-matched v))
(define (thread-total v) (%check-thread 'mail/store:thread-total v) (%thread-total v))
(define (thread-authors v) (%check-thread 'mail/store:thread-authors v) (%thread-authors v))
(define (thread-subject v) (%check-thread 'mail/store:thread-subject v) (%thread-subject v))
(define (thread-tags v) (%check-thread 'mail/store:thread-tags v) (%thread-tags v))
(define (thread-query v) (%check-thread 'mail/store:thread-query v) (%thread-query v))
(define (thread-ids v) (%check-thread 'mail/store:thread-ids v) (%thread-ids v))
(define (thread-matched-ids v) (%check-thread 'mail/store:thread-matched-ids v) (%thread-matched-ids v))
(define (message-id v) (%check-message 'mail/store:message-id v) (%message-id v))
(define (message-date v) (%check-message 'mail/store:message-date v) (%message-date v))
(define (message-tags v) (%check-message 'mail/store:message-tags v) (%message-tags v))
(define (message-files v) (%check-message 'mail/store:message-files v) (%message-files v))
(define (message-parts v) (%check-message 'mail/store:message-parts v) (%message-parts v))
(define (message-too-large? v) (%check-message 'mail/store:message-too-large? v) (%message-too-large? v))
(define (part-id v) (%check-part 'mail/store:part-id v) (%part-id v))
(define (part-type v) (%check-part 'mail/store:part-type v) (%part-type v))
(define (part-file-name v) (%check-part 'mail/store:part-file-name v) (%part-file-name v))
(define (part-size v) (%check-part 'mail/store:part-size v) (%part-size v))
(define (part-disposition v) (%check-part 'mail/store:part-disposition v) (%part-disposition v))
(define (part-content-id v) (%check-part 'mail/store:part-content-id v) (%part-content-id v))
(define (part-text v) (%check-part 'mail/store:part-text v) (%part-text v))
(define (part-headers v) (%check-part 'mail/store:part-headers v) (%part-headers v))
(define (part-children v) (%check-part 'mail/store:part-children v) (%part-children v))

(define (message-header message name)
  (unless (message? message) (assertion-violation 'mail/store:message-header "not a message" message))
  (unless (string? name) (assertion-violation 'mail/store:message-header "not a header name" name))
  (let ([pair (find (lambda (p) (string-ci=? (car p) name)) (%message-headers message))])
    (and pair (cdr pair))))

(define (%field object key)
  (let ([pair (assoc key object)])
    (and pair (not (eq? (cdr pair) 'null)) (cdr pair))))

(define (%strings v) (if (vector? v) (vector->list v) '()))

;; notmuch's own stable query names each message as id:X, quoting by
;; Xapian's rule, so the ids are read back from it.
(define (%query-ids query)
  (let ([n (string-length query)])
    (let loop ([i 0] [ids '()])
      (cond
        [(fx>= i n) (reverse ids)]
        [(char=? (string-ref query i) #\space) (loop (fx+ i 1) ids)]
        [(and (fx<= (fx+ i 3) n) (string=? (substring query i (fx+ i 3)) "id:"))
         (let ([start (fx+ i 3)])
           (if (and (fx< start n) (char=? (string-ref query start) #\"))
               (let quoted ([j (fx+ start 1)] [chars '()])
                 (cond
                   [(fx>= j n) (loop j (cons (list->string (reverse chars)) ids))]
                   [(char=? (string-ref query j) #\")
                    (if (and (fx< (fx+ j 1) n) (char=? (string-ref query (fx+ j 1)) #\"))
                        (quoted (fx+ j 2) (cons #\" chars))
                        (loop (fx+ j 1) (cons (list->string (reverse chars)) ids)))]
                   [else (quoted (fx+ j 1) (cons (string-ref query j) chars))]))
               (let bare ([j start])
                 (if (or (fx>= j n) (char=? (string-ref query j) #\space))
                     (loop j (cons (substring query start j) ids))
                     (bare (fx+ j 1))))))]
        [else (let skip ([j i]) (if (or (fx>= j n) (char=? (string-ref query j) #\space)) (loop j ids) (skip (fx+ j 1))))]))))

;; A header can be as long as a text, so one that is kept is cut.
(define %kept-characters 1000)

(define (%cut s) (if (and (string? s) (fx> (string-length s) %kept-characters)) (substring s 0 %kept-characters) s))

(define (%thread-of object)
  (let* ([lists (map (lambda (q) (if (string? q) q "")) (%strings (%field object "query")))]
         [queries (filter (lambda (q) (not (string=? q ""))) lists)]
         [query (if (fx= (length queries) 1)
                    (car queries)
                    (%join (map (lambda (q) (string-append "(" q ")")) queries) " or "))]
         [ids (map %query-ids lists)])
    (%make-thread (%field object "thread") (%field object "timestamp") (%field object "matched") (%field object "total")
                  (%cut (or (%field object "authors") "")) (%cut (or (%field object "subject") ""))
                  (map %cut (%strings (%field object "tags")))
                  query (if (pair? ids) (car ids) '()) (apply append ids))))

(define (%utf8-length s)
  (let loop ([i 0] [n 0])
    (if (fx= i (string-length s))
        n
        (let ([c (string-ref s i)])
          (loop (fx+ i 1) (fx+ n (cond [(char<=? c #\x7f) 1] [(char<=? c #\x7ff) 2] [(char<=? c #\xffff) 3] [else 4])))))))

;; notmuch gives a part's length in the file, where base64 takes four
;; characters for three bytes and a line break after each 76.
(define (%size-of p)
  (let ([text (%field p "content")] [encoded (%field p "content-length")] [encoding (%field p "content-transfer-encoding")])
    (cond
      [(string? text) (%utf8-length text)]
      [(and encoded encoding (string-ci=? encoding "base64")) (quotient (* encoded 76 3) (* 77 4))]
      [else encoded])))

(define (%part-of p)
  (let* ([content (%field p "content")] [children (%strings content)])
    (%make-part (%field p "id") (or (%field p "content-type") "") (%field p "filename") (%size-of p)
                (%field p "content-disposition") (%field p "content-id") (and (string? content) content)
                (or (exists (lambda (child) (%field child "headers")) children) '())
                (apply append
                  (map (lambda (child)
                         (cond
                           [(%field child "content-type") (list (%part-of child))]
                           [(%field child "body") => (lambda (body) (map %part-of (%strings body)))]
                           [else '()]))
                       children)))))

(define (%message-of object too-large?)
  (%make-message (%field object "id") (%field object "timestamp") (%strings (%field object "tags"))
                 (%strings (%field object "filename")) (map %part-of (%strings (%field object "body")))
                 too-large? (or (%field object "headers") '())))

;; notmuch show nests each reply in its parent, and gives null for a
;; message of the thread the query does not match.
(define (%shown-objects shown)
  (let walk ([trees (apply append (map %strings (%strings shown)))] [found '()])
    (fold-left
      (lambda (found tree)
        (let ([tree (%strings tree)])
          (if (null? tree)
              found
              (let ([found (if (pair? (car tree)) (cons (car tree) found) found)])
                (if (pair? (cdr tree)) (walk (%strings (cadr tree)) found) found)))))
      found trees)))

;; A long chain of replies nests notmuch's JSON as deep as it is long, and
;; notmuch passes on a message's bytes in an unknown charset as they are.
;; A raise in a job is reported as well as raised, so the failure comes
;; back as #f.
(jobs:define-worker (%json-reader bytes emit)
  (import (json))
  (emit (guard (c [(json-error? c) #f])
          (parameterize ([json-max-depth (most-positive-fixnum)])
            (string->json (utf8->string bytes))))))

(define (%json-of bytes)
  (or (jobs:call %json-reader bytes)
      (raise (%failed "notmuch's answer cannot be read"))))

(define (%notmuch-json arguments) (%json-of (%notmuch arguments #f)))

(define (%check-query who q)
  (unless (string? q) (assertion-violation who "not a query" q)))

(define (%check-limit who limit)
  (unless (and (fixnum? limit) (fx> limit 0)) (assertion-violation who "not a positive number" limit)))

(define %thread-output (* 64 1024 1024))
(define %message-output (* 16 1024 1024))

(define (%search-arguments output offset limit query hidden?)
  (list "search" "--format=json" "--format-version=5" output "--sort=newest-first" (format "--offset=~a" offset) (format "--limit=~a" limit)
        (%exclude-argument hidden?) "--query=sexp" "--" query))

;; One subject can be 40 MB long, and then only what the index holds of
;; its thread is read.
(define (%thread-without-headers offset query hidden?)
  (map (lambda (id)
         (let* ([within (format "(and (thread ~a) ~a)" (%sexp-string id) query)]
                [strings (lambda (output query hidden?)
                           (%strings (%notmuch-json (list "search" "--format=json" output (%exclude-argument hidden?)
                                                          "--query=sexp" "--" query))))]
                [ids (strings "--output=messages" (format "(thread ~a)" (%sexp-string id)) #t)]
                [matched (strings "--output=messages" within hidden?)])
           (%make-thread id 0 (length matched) (length ids) "" ""
             (map %cut (strings "--output=tags" (format "(thread ~a)" (%sexp-string id)) #t))
             (%join (map (lambda (id) (string-append "id:" (%always-quoted id))) ids) " or ") matched ids)))
       (%strings (%notmuch-json (%search-arguments "--output=threads" offset 1 query hidden?)))))

(define (%threads-within offset limit query hidden?)
  (let ([bytes (%notmuch-within %thread-output
                 (%search-arguments "--output=summary" offset limit query hidden?))])
    (cond
      [bytes (map %thread-of (%strings (%json-of bytes)))]
      [(fx= limit 1) (%thread-without-headers offset query hidden?)]
      [else
       (let* ([half (fxquotient limit 2)] [newer (%threads-within offset half query hidden?)])
         (append newer (%threads-within (fx+ offset half) (fx- limit half) query hidden?)))])))

;; Mail that arrives between two halves moves a thread from one to the
;; other.
(define (%each-once threads)
  (let ([seen (make-hashtable string-hash string=?)])
    (filter (lambda (t)
              (let ([new? (not (hashtable-contains? seen (%thread-id t)))]) (hashtable-set! seen (%thread-id t) #t) new?))
            threads)))

(define (search query limit hidden?)
  (%check-query 'mail/store:search query)
  (%check-limit 'mail/store:search limit)
  (%require-notmuch!)
  (guard (c [(failed-condition? c) (raise (%reading-failure c (list query)))])
    (%each-once (%threads-within 0 limit (%reading-query query hidden?) hidden?))))

(define count
  (case-lambda
    [(query) (count query #f)]
    [(query hidden?)
     (%check-query 'mail/store:count query)
     (%require-notmuch!)
     (string->number
       (%trim
         (utf8->string
           (guard (c [(failed-condition? c) (raise (%reading-failure c (list query)))])
             (%notmuch (list "count" (%exclude-argument hidden?) "--query=sexp" "--" (%reading-query query hidden?)) #f)))))]))

;; notmuch opens a message's file to read it, so a file mbsync renamed
;; since the last index fails the read until an index. indexed is called
;; only once the read then works: what shows mail reads again when told of
;; a change, and a file that stays unreadable would have it read for ever.
(define (%indexing-once indexed thunk)
  (guard (c [(and (failed-condition? c) (%starts-with? (condition-message c) "Error opening "))
             (%serially (lambda () (%index! #f)))
             (call-with-values thunk (lambda results (indexed) (apply values results)))])
    (thunk)))

(define (%show-arguments body ids)
  (list "show" "--format=json" "--format-version=5" "--include-html" body "--entire-thread=false" "--exclude=false"
        "--query=sexp" "--" (%ids-sexp ids)))

(define (%shown-within limit ids)
  (let* ([arguments (%show-arguments "--body=true" ids)] [bytes (%notmuch-within limit arguments)])
    (and bytes (map (lambda (object) (%message-of object #f)) (%shown-objects (%json-of bytes))))))

(define (%without-bodies ids too-large?)
  (let ([bytes (%notmuch-within %message-output (%show-arguments "--body=false" ids))])
    (and bytes (map (lambda (object) (%message-of object too-large?)) (%shown-objects (%json-of bytes))))))

;; Headers alone can pass every limit too, and then only what the index
;; holds of the message is read.
(define (%without-headers id)
  (let* ([output (lambda (kind)
                   (%strings
                     (%notmuch-json
                       (list "search" kind "--format=json" "--exclude=false" "--query=sexp" "--" (%ids-sexp (list id))))))]
         [files (output "--output=files")])
    (if (null? files) '() (list (%make-message id #f (output "--output=tags") files '() #t '())))))

(define (%headers-alone id too-large?) (or (%without-bodies (list id) too-large?) (%without-headers id)))

(define (%shown-alone id) (or (%shown-within %message-output (list id)) (%headers-alone id #t)))

(define (%in-order ids messages)
  (let ([found (make-hashtable string-hash string=?)])
    (for-each (lambda (m) (hashtable-set! found (%message-id m) m)) messages)
    (%filter-map (lambda (id) (hashtable-ref found id #f)) ids)))

(define (%check-ids who ids)
  (unless (and (list? ids) (for-all string? ids)) (assertion-violation who "not a list of message ids" ids)))

(define (thread-message-ids thread-id hidden?)
  (unless (string? thread-id) (assertion-violation 'mail/store:thread-message-ids "not a thread id" thread-id))
  (%require-notmuch!)
  (%strings
    (%notmuch-json
      (list "search" "--output=messages" "--format=json" "--sort=newest-first" (%exclude-argument hidden?)
            "--query=sexp" "--" (%visible (format "(thread ~a)" (%sexp-string thread-id)) hidden?)))))

(define (%headers-of ids indexed)
  (define (read thunk) (let ([found (%indexing-once indexed thunk)]) (and found (map without-text found))))
  (apply append
    (map (lambda (run)
           (let ([together (read (lambda () (%without-bodies run #f)))])
             (if together
                 (%in-order run together)
                 (apply append (map (lambda (id) (read (lambda () (%headers-alone id #f)))) run)))))
         (%id-runs ids))))

(define (messages ids)
  (%check-ids 'mail/store:messages ids)
  (%require-notmuch!)
  (%headers-of ids changed))

;; Messages of a stranger's making can take 16 MB each, so those of a run
;; too large to read at once are read, handed over and let go one by one.
(define (read-messages ids proc)
  (%check-ids 'mail/store:read-messages ids)
  (unless (procedure? proc) (assertion-violation 'mail/store:read-messages "not a procedure" proc))
  (%require-notmuch!)
  (let next-run ([runs (%id-runs ids)])
    (when (pair? runs)
      (let ([together (%indexing-once changed (lambda () (%shown-within %thread-output (car runs))))])
        (when (if together
                  (let next ([messages (%in-order (car runs) together)])
                    (or (null? messages) (and (proc (car messages)) (next (cdr messages)))))
                  (let next ([ids (car runs)])
                    (or (null? ids)
                        (let ([message (%indexing-once changed (lambda () (%shown-alone (car ids))))])
                          (and (or (null? message) (proc (car message))) (next (cdr ids)))))))
          (next-run (cdr runs)))))))

(define (%cut-headers headers) (map (lambda (pair) (cons (car pair) (%cut (cdr pair)))) headers))

(define (%part-without-text p)
  (%make-part (%part-id p) (%cut (%part-type p)) (%cut (%part-file-name p)) (%part-size p) (%cut (%part-disposition p))
              (%cut (%part-content-id p)) #f (%cut-headers (%part-headers p)) (map %part-without-text (%part-children p))))

(define (without-text message)
  (%check-message 'mail/store:without-text message)
  (%make-message (%message-id message) (%message-date message) (%message-tags message) (%message-files message)
                 (map %part-without-text (%message-parts message)) (%message-too-large? message)
                 (%cut-headers (%message-headers message))))

(define (%message-bytes message arguments)
  (%require-notmuch!)
  (%indexing-once changed
    (lambda ()
      (%notmuch (append '("show" "--format=raw") arguments
                        (list "--exclude=false" "--query=sexp" "--" (%ids-sexp (list (%message-id message)))))
                #f))))

(define (part-bytes message part)
  (%check-message 'mail/store:part-bytes message)
  (%check-part 'mail/store:part-bytes part)
  (%message-bytes message (list (format "--part=~a" (%part-id part)))))

(define (raw message)
  (%check-message 'mail/store:raw message)
  (%message-bytes message '()))

(define (tags)
  (%require-notmuch!)
  (list-sort string<? (%strings (%notmuch-json '("search" "--output=tags" "--format=json" "--exclude=false" "*")))))

(define (%prefix-ci? prefix s)
  (and (fx<= (string-length prefix) (string-length s))
       (string-ci=? prefix (substring s 0 (string-length prefix)))))

(define %most-addresses 5000)

(define (addresses)
  (let ([mine (%all-addresses)])
    (when (null? mine) (%no-account-error 'mail/store:addresses))
    (%require-notmuch!)
    (let* ([from (format "(or ~a)" (%join (map (lambda (a) (format "(from ~a)" (%sexp-string a))) mine) " "))]
           [found (%strings (%notmuch-json (list "address" "--format=json" "--output=recipients" "--output=count"
                                                 "--deduplicate=address" "--exclude=true" "--query=sexp" "--"
                                                 (%visible from #f))))]
           [ranked (list-sort (lambda (a b)
                                (let ([ca (or (%field a "count") 0)] [cb (or (%field b "count") 0)])
                                  (or (> ca cb)
                                      (and (= ca cb)
                                           (let ([na (or (%field a "name") "")] [nb (or (%field b "name") "")])
                                             (or (string-ci<? na nb)
                                                 (and (string-ci=? na nb)
                                                      (string-ci<? (or (%field a "address") "") (or (%field b "address") "")))))))))
                              found)])
      (map (lambda (o) (%field o "name-addr")) (list-head ranked (fxmin %most-addresses (length ranked)))))))

(define (%address-of name-addr)
  (let ([open (%string-last-index name-addr #\<)] [close (%string-last-index name-addr #\>)])
    (if (and open close (fx< open close))
        (substring name-addr (fx+ open 1) close)
        (%trim name-addr))))

;; A display name with a character RFC 5322 reserves goes in quotes.
(define (%name-addr name address)
  (if (exists (lambda (c) (memv c '(#\( #\) #\< #\> #\[ #\] #\: #\; #\@ #\\ #\, #\. #\"))) (string->list name))
      (format "\"~a\" <~a>" (%replace-all (%replace-all name "\\" "\\\\") "\"" "\\\"") address)
      (format "~a <~a>" name address)))

(define (account-senders account)
  (%check-account 'mail/store:account-senders account)
  (let ([name (or (%account-from-name account) (%setting "user.name") "")])
    (map (lambda (address) (if (string=? name "") address (%name-addr name address))) (%account-addresses account))))

(define (%reply-headers who message reply-to)
  (%check-message who message)
  (%require-notmuch!)
  (let* ([reply (%indexing-once changed
                  (lambda ()
                    (%notmuch-json (list "reply" "--format=json" "--format-version=5" reply-to "--query=sexp" "--"
                                         (%ids-sexp (list (%message-id message)))))))]
         [headers (or (%field reply "reply-headers") '())]
         [get (lambda (name) (let ([pair (find (lambda (p) (string-ci=? (car p) name)) headers)]) (and pair (cdr pair))))]
         [from (get "From")]
         [account (and from (account-for-address (%address-of from)))]
         [from (if (and account (%account-from-name account)) (%name-addr (%account-from-name account) (%address-of from)) from)])
    (filter (lambda (pair) (and (cdr pair) (not (string=? (cdr pair) ""))))
            (list (cons "Subject" (get "Subject")) (cons "From" from) (cons "To" (get "To")) (cons "Cc" (get "Cc"))
                  (cons "In-Reply-To" (get "In-Reply-To")) (cons "References" (get "References"))))))

(define (reply-headers message) (%reply-headers 'mail/store:reply-headers message "--reply-to=all"))

(define (reply-to-sender-headers message) (%reply-headers 'mail/store:reply-to-sender-headers message "--reply-to=sender"))

;; Every change waits for those called before it, as alot queues its
;; writes, so a triage step never reads tags another step is changing.
;; The turn's holder does not queue behind itself: a reading that indexes
;; does so inside a step too.
(define %writer #f)
(define %waiting '())

(define (%release! task)
  (when (eq? %writer task)
    (if (null? %waiting)
        (set! %writer #f)
        (let ([next (car %waiting)])
          (set! %waiting (cdr %waiting))
          (set! %writer (car next))
          ((cdr next) void)))))

(define (%acquire! task)
  (if (not %writer)
      (set! %writer task)
      (let ([taken? #f])
        (mail/cleanup:after
          (lambda ()
            (suspend (lambda (resume) (set! %waiting (append %waiting (list (cons task resume))))))
            (set! taken? #t))
          (lambda ()
            (unless taken?
              (set! %waiting (remp (lambda (waiter) (eq? (car waiter) task)) %waiting))
              (%release! task)))))))

(define (%serially thunk)
  (let ([task (current-task)])
    (if (eq? %writer task)
        (thunk)
        (begin
          (%acquire! task)
          (mail/cleanup:after thunk (lambda () (%release! task)))))))

;; Batch lines take a tag hex-encoded; notmuch.el encodes the same
;; characters (notmuch-hex-encode).
(define (%encoded-tag tag)
  (let-values ([(out done) (open-string-output-port)])
    (for-each
      (lambda (b)
        (let ([c (integer->char b)])
          (if (and (fx< b 128) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\+ #\- #\_ #\@ #\= #\. #\, #\:))))
              (put-char out c)
              (put-string out (format "%~2,'0x" b)))))
      (bytevector->u8-list (string->utf8 tag)))
    (done)))

(define (%batch-line changes sexp)
  (format "~a -- ~a\n"
    (%join (map (lambda (c) (string-append (substring c 0 1) (%encoded-tag (substring c 1 (string-length c))))) changes) " ")
    sexp))

(define (%check-changes who changes)
  (unless (list? changes) (assertion-violation who "not a list of tag changes" changes))
  (for-each
    (lambda (c)
      (unless (and (string? c) (fx> (string-length c) 1) (memv (string-ref c 0) '(#\+ #\-)))
        (error who (format "not a tag change: ~a" c))))
    changes))

;; For what must find no file moved by a change made meanwhile.
(define (alone thunk)
  (unless (procedure? thunk) (assertion-violation 'mail/store:alone "not a procedure" thunk))
  (%serially thunk))

(define (%tag-lines! lines)
  (unless (null? lines)
    (%notmuch '("tag" "--batch" "--query=sexp") (apply string-append lines))))

;; A tag kept as a flag of a file's name is lost at the next index when the
;; file was renamed since the last: notmuch finds no file to rename, says
;; nothing, and then takes the tags from the name it finds.
(define (%files-there? ids)
  (for-all file-exists?
    (%strings (%notmuch-json (list "search" "--output=files" "--format=json" "--exclude=false" "--query=sexp" "--" (%ids-sexp ids))))))

(define (tag! ids changes)
  (%check-ids 'mail/store:tag! ids)
  (%check-changes 'mail/store:tag! changes)
  (%require-notmuch!)
  (unless (or (null? ids) (null? changes))
    (let ([runs (%id-runs ids)])
      (%serially
        (lambda ()
          (unless (for-all %files-there? runs) (%index! #f))
          (%tag-lines! (map (lambda (run) (%batch-line changes (%ids-sexp run))) runs)))))
    (changed)))

(define (%index-count output)
  (let ([words (%words output)])
    (let loop ([ws words])
      (cond
        [(or (null? ws) (null? (cdr ws))) 0]
        [(and (string=? (car ws) "Added") (string->number (cadr ws))) => (lambda (n) n)]
        [else (loop (cdr ws))]))))

(define (%index! hooks?)
  (cond [(%missing-folder) => (lambda (folder) (raise (%failed (not-there-text folder))))])
  (%index-count (utf8->string (%notmuch (if hooks? '("new") '("new" "--no-hooks")) #f))))

(define (index!)
  (let ([added (%serially (lambda () (%index! #t)))])
    (changed)
    added))

(define (%header-end bytes)
  (let ([n (bytevector-length bytes)])
    (let loop ([i 0])
      (cond
        [(fx>= (fx+ i 1) n) n]
        [(and (fx= (bytevector-u8-ref bytes i) 10)
              (or (fx= (bytevector-u8-ref bytes (fx+ i 1)) 10)
                  (and (fx< (fx+ i 2) n) (fx= (bytevector-u8-ref bytes (fx+ i 1)) 13) (fx= (bytevector-u8-ref bytes (fx+ i 2)) 10))))
         i]
        [else (loop (fx+ i 1))]))))

(define (header-value bytes name)
  (define who 'mail/store:header-value)
  (unless (bytevector? bytes) (assertion-violation who "not a bytevector" bytes))
  (unless (string? name) (assertion-violation who "not a header name" name))
  (let* ([end (%header-end bytes)] [header (make-bytevector end)] [prefix (string-append name ":")])
    (define (continuations lines)
      (if (and (pair? lines) (fx> (string-length (car lines)) 0) (memv (string-ref (car lines) 0) '(#\space #\tab)))
          (cons (car lines) (continuations (cdr lines)))
          '()))
    (bytevector-copy! bytes 0 header 0 end)
    (let loop ([lines (%lines (utf8->string header))])
      (cond
        [(or (null? lines) (string=? (car lines) "")) #f]
        [(%prefix-ci? prefix (car lines))
         (%trim (apply string-append (substring (car lines) (string-length prefix) (string-length (car lines)))
                  (continuations (cdr lines))))]
        [else (loop (cdr lines))]))))

(define (%message-id-of bytes)
  (let* ([value (or (header-value bytes "Message-ID") "")] [open (%string-index value #\<)] [close (%string-last-index value #\>)])
    (cond
      [(and open close (fx< open close)) (substring value (fx+ open 1) close)]
      [(string=? value "") #f]
      [else value])))

(define (%server-folder-error who account role)
  (if (eq? role 'sent)
      (error who (format "~a's server files its own sent mail" (%account-name account)))
      (error who (format "~a archives by removing mail from its inbox, so it has no archive folder" (%account-name account)))))

(define (insert! account role bytes changes)
  (define who 'mail/store:insert!)
  (%check-account who account)
  (%check-role who role)
  (unless (bytevector? bytes) (assertion-violation who "not a bytevector" bytes))
  (%check-changes who changes)
  (for-each
    (lambda (c)
      (when (char=? (string-ref c 1) #\-)
        (error who (format "notmuch insert reads a tag starting with - as an option: ~a" c))))
    changes)
  (let ([folder (%role-folder account role)] [id (%message-id-of bytes)])
    (unless folder (%server-folder-error who account role))
    (unless id (error who "a message to insert needs a Message-ID"))
    (%serially (lambda () (%notmuch (cons* "insert" (string-append "--folder=" folder) changes) bytes)))
    (changed)
    id))

(define (%file-relative path)
  (let ([root (string-append (%mail-root) "/")])
    (if (%starts-with? path root) (substring path (string-length root) (string-length path)) path)))

(define (%file-folder path)
  (let* ([relative (%file-relative path)] [slash (%string-last-index relative #\/)])
    (if slash
        (let* ([inner (substring relative 0 slash)] [up (%string-last-index inner #\/)])
          (if (and up (member (substring inner (fx+ up 1) (string-length inner)) '("cur" "new")))
              (substring inner 0 up)
              inner))
        "")))

(define (%file-account path)
  (let ([relative (%file-relative path)])
    (let ([entry (find (lambda (e) (%starts-with? relative (string-append (%account-maildir (cdr e)) "/")))
                       (%account-entries))])
      (and entry (cdr entry)))))

(define (message-account message)
  (%check-message 'mail/store:message-account message)
  (let ([files (%message-files message)])
    (and (pair? files) (%file-account (car files)))))

(define (%base-name path)
  (let ([slash (%string-last-index path #\/)])
    (if slash (substring path (fx+ slash 1) (string-length path)) path)))

;; mbsync names its files ,U=N, which a file moved to another folder must
;; lose ("stripping the ,U=nnn infix is sufficient", mbsync's manual).
(define (%moved-name name)
  (let* ([info (%find-string name ":2,")]
         [unique (if info (substring name 0 info) name)]
         [flags (if info (substring name info (string-length name)) ":2,")]
         [u (%find-string unique ",U=")])
    (string-append
      (if u
          (let skip ([j (fx+ u 3)])
            (if (and (fx< j (string-length unique)) (char-numeric? (string-ref unique j)))
                (skip (fx+ j 1))
                (string-append (substring unique 0 u) (substring unique j (string-length unique)))))
          unique)
      flags)))

(define (%folder-path folder) (string-append (%mail-root) "/" folder))

(define (%folder-there? folder) (file-directory? (string-append (%folder-path folder) "/cur")))

;; A folder made here would be made on the server too, beside the one the
;; provider names otherwise.
(define (%require-folder! folder)
  (unless (%folder-there? folder)
    (raise (%failed (format "the folder ~a is missing" (%short-path (%folder-path folder)))))))

(define (require-folder! account role)
  (%check-account 'mail/store:require-folder! account)
  (%check-role 'mail/store:require-folder! role)
  (let ([folder (%role-folder account role)])
    (when folder
      (%require-notmuch!)
      (%require-folder! folder))))

(define (%flags name) (let ([info (%find-string name ":2,")]) (if info (substring name info (string-length name)) ":2,")))

(define %copies 0)

;; Chez's random starts from one seed in every process, so a name takes
;; the time to the nanosecond too, and one that exists is passed over.
(define (%new-name folder flags)
  (set! %copies (fx+ %copies 1))
  (let* ([now (current-time)]
         [name (format "~a.M~aC~aR~a.tuna~a" (time-second now) (time-nanosecond now) %copies (random 1000000000) flags)])
    (if (file-exists? (string-append (%folder-path folder) "/cur/" name)) (%new-name folder flags) name)))

;; A rename replaces a file that has the name already.
(define (%move-file! path folder)
  (%require-folder! folder)
  (let* ([in-cur (lambda (name) (string-append (%folder-path folder) "/cur/" name))]
         [kept (in-cur (%moved-name (%base-name path)))]
         [target (if (file-exists? kept) (in-cur (%new-name folder (%flags (%base-name path)))) kept)])
    (rename-file path target)
    target))

;; A copy keeps its file's modification time, which mbsync with
;; CopyArrivalDate gives the server as the arrival date. It is made in
;; tmp, as Maildir has it, since a disk that fills up leaves half a file,
;; which mbsync would send from cur.
(define (%copy-file! path folder)
  (%require-folder! folder)
  (let* ([name (%new-name folder (%flags (%base-name path)))]
         [made (string-append (%folder-path folder) "/tmp/" name)]
         [target (string-append (%folder-path folder) "/cur/" name)])
    (let-values ([(status out err) (processes:run "cp" (list "-p" path made) #f (processes:options [separate-stderr #t]))])
      (unless (eqv? status 0)
        (delete-file made #f)
        (raise (%failed (utf8->string err)))))
    (rename-file made target)
    target))

(define (%in-folder? relative folder)
  (or (string=? relative folder) (%starts-with? relative (string-append folder "/"))))

(define (%file-in folder files)
  (find (lambda (f) (string=? (%file-folder f) folder)) files))

;; A folder deleted in another client lands under the trash.
(define (%in-role? f role)
  (let* ([a (%file-account f)] [folder (and a (%role-folder a role))])
    (and folder
         (if (memq role '(drafts trash spam)) (%in-folder? (%file-folder f) folder) (string=? (%file-folder f) folder)))))

(define (%files-in role files) (filter (lambda (f) (%in-role? f role)) files))

(define (%hidden-files files) (append (%files-in 'trash files) (%files-in 'spam files)))

;; As remove-from-folder! finds the files it deletes.
(define (in-folder? message role)
  (%check-message 'mail/store:in-folder? message)
  (%check-role 'mail/store:in-folder? role)
  (exists (lambda (f) (let ([a (%file-account f)]) (and a (equal? (%file-folder f) (%role-folder a role))))) (%message-files message)))

(define (%kept-file? f)
  (and (%file-account f) (not (exists (lambda (role) (%in-role? f role)) '(drafts trash spam)))))

(define (%kept-beside f files)
  (find (lambda (other)
          (and (eq? (%file-account other) (%file-account f)) (%kept-file? other) (not (%in-role? other 'inbox)) (file-exists? other)))
        files))

;; mbsync renames a file whose flags the server changed. A tag kept as a
;; flag of a name notmuch does not know is lost, and such a file cannot be
;; moved.
(define (%stored ids)
  (let ([found (%headers-of ids void)])
    (if (for-all (lambda (m) (for-all file-exists? (%message-files m))) found)
        found
        (begin (%index! #f) (%headers-of ids void)))))

;; A file renamed since it was found is looked for once more in the folder
;; it was in, and nowhere else: one that has left it was moved by someone.
(define (%with-file id path files proc)
  (define (look-again)
    (%index! #f)
    (let* ([found (%headers-of (list id) void)] [files (if (null? found) '() (%message-files (car found)))]
           [again (%file-in (%file-folder path) files)])
      (and again (file-exists? again) (proc again files))))
  (if (file-exists? path)
      (guard (c [(and (error? c) (not (file-exists? path))) (look-again)]) (proc path files))
      (look-again)))

(define-record-type (%move %make-move %move?)
  (sealed #t)
  (fields kind from to path))

(define-record-type (%entry %make-entry %entry?)
  (sealed #t)
  (fields id (mutable moves) (mutable removed) (mutable added)))

(define-record-type (%step %make-step %step?)
  (sealed #t)
  (fields name what entries))

(define %most-steps 100)

(define %history '())

(define (%remember! name what entries)
  (let ([steps (cons (%make-step name what entries) %history)])
    (set! %history (list-head steps (fxmin %most-steps (length steps))))))

(define (%make-entries) (make-hashtable string-hash string=?))

(define (%entry-list entries) (vector->list (hashtable-values entries)))

(define (%entry-for entries id)
  (or (hashtable-ref entries id #f)
      (let ([e (%make-entry id '() '() '())])
        (hashtable-set! entries id e)
        e)))

(define (%note-move! entries id kind from to path)
  (let ([e (%entry-for entries id)]) (%entry-moves-set! e (cons (%make-move kind from to path) (%entry-moves e)))))

(define (%move! entries id path files role)
  (let ([to (%role-folder (%file-account path) role)])
    (%with-file id path files (lambda (path files) (%note-move! entries id 'move (%file-folder path) to (%move-file! path to))))))

(define (%archive-message! m entries)
  (let ([files (%message-files m)] [id (%message-id m)] [no-other-copy? #f])
    (for-each
      (lambda (f)
        (if (%role-folder (%file-account f) 'archive)
            (%move! entries id f files 'archive)
            ;; Looking for a renamed file pauses, and the other copy can go
            ;; meanwhile, so it is looked for right before the deletion.
            (%with-file id f files
              (lambda (path files)
                (let ([other (%kept-beside path files)])
                  (cond
                    [other (delete-file path #t) (%note-move! entries id 'delete (%file-folder path) other path)]
                    [else (set! no-other-copy? #t)]))))))
      (%files-in 'inbox files))
    no-other-copy?))

;; A message in the trash or spam already is left there, and so are its
;; other copies.
(define (%move-out! m entries role drafts?)
  (let* ([files (%message-files m)] [inbox (%files-in 'inbox files)] [drafts (%files-in 'drafts files)] [kept (find %kept-file? files)])
    (for-each (lambda (f) (%move! entries (%message-id m) f files role))
      (cond
        [(pair? (%hidden-files files)) '()]
        [(pair? inbox) inbox]
        [(and drafts? (pair? drafts)) drafts]
        [kept (filter (lambda (f) (string=? (%file-folder f) (%file-folder kept))) files)]
        [else '()]))))

(define (%move-to-inbox! m entries hidden?)
  (let* ([files (%message-files m)] [id (%message-id m)] [hidden (%hidden-files files)] [archived (%files-in 'archive files)]
         [copied (find (lambda (f) (and (%kept-file? f) (not (%role-folder (%file-account f) 'archive)))) files)])
    (cond
      [(pair? hidden) (when hidden? (for-each (lambda (f) (%move! entries id f files 'inbox)) hidden))]
      [(pair? (%files-in 'inbox files)) (void)]
      [(pair? archived) (%move! entries id (car archived) files 'inbox)]
      [(and copied (not (%mine? m)))
       (let ([inbox (%role-folder (%file-account copied) 'inbox)])
         (%with-file id copied files (lambda (path files) (%note-move! entries id 'copy path inbox (%copy-file! path inbox)))))])))

(define (%mine? m)
  (let ([from (message-header m "From")])
    (and from (exists (lambda (a) (string-ci=? a (%address-of from))) (%all-addresses)))))

(define (%change-tags! found entries removed added)
  (%tag-lines!
    (%filter-map
      (lambda (m)
        (let* ([have (%message-tags m)]
               [gone (filter (lambda (t) (member t have)) removed)]
               [new (filter (lambda (t) (not (member t have))) added)])
          (and (or (pair? gone) (pair? new))
               (let ([e (%entry-for entries (%message-id m))])
                 (%entry-removed-set! e gone)
                 (%entry-added-set! e new)
                 (%tag-line (%message-id m) new gone)))))
      found)))

(define (%tag-line id added removed)
  (%batch-line (append (map (lambda (t) (string-append "+" t)) added) (map (lambda (t) (string-append "-" t)) removed))
               (%ids-sexp (list id))))

;; A file that a sync renamed is known by the folder the move put it in,
;; and one that notmuch does not know, as while another program indexes,
;; by its path. A copy is deleted only while the message has another file.
;; An undo tried again finds what the first did in its old folder, and one
;; whose old folder is gone would fail for ever.
(define (%take-back-move! move files)
  (let* ([path (%move-path move)] [from (%move-from move)] [to (%move-to move)]
         [there (lambda (folder) (find file-exists? (cons path (filter (lambda (f) (string=? (%file-folder f) folder)) files))))])
    (case (%move-kind move)
      [(move)
       (let ([moved (there to)])
         (cond
           [(not (%folder-there? from)) #f]
           [moved (%move-file! moved from) #t]
           [else (and (there from) #t)]))]
      [(delete)
       (let ([source (%kept-beside path (cons to files))])
         (cond
           [(there from) #t]
           [(and source (%folder-there? from)) (%copy-file! source from) #t]
           [else #f]))]
      [(copy)
       (let ([copy (there to)])
         (and copy (exists (lambda (f) (and (not (string=? (%base-name f) (%base-name copy))) (file-exists? f))) (cons from files))
              (begin (delete-file copy #t) #t)))])))

(define (%index-failure) (guard (c [(failed-condition? c) c]) (%index! #f) #f))

(define (%messages-now entries unread)
  (let ([table (make-hashtable string-hash string=?)])
    (for-each (lambda (m) (hashtable-set! table (%message-id m) m))
      (guard (c [(and unread (failed-condition? c)) '()]) (%headers-of (map %entry-id entries) void)))
    table))

;; Only what the step did and what still stands is taken back, so a change
;; a sync or another program made since is kept. A disk too full for
;; notmuch's index still has its files moved back, by the paths they were
;; moved to; one not found so may only be unknown to notmuch.
(define (%take-back! entries)
  (let* ([unread (%index-failure)] [now (%messages-now entries unread)]
         [stood? (lambda (e)
                   (let* ([m (hashtable-ref now (%entry-id e) #f)] [files (if m (%message-files m) '())]
                          [moves (map (lambda (move) (%take-back-move! move files)) (%entry-moves e))])
                     (and (or m (pair? moves)) (for-all values moves))))]
         [moved (length (remp values (map stood? entries)))]
         [unindexed (if (exists (lambda (e) (pair? (%entry-moves e))) entries) (%index-failure) unread)])
    (when (and unread (fx> moved 0)) (raise unread))
    (%tag-lines!
      (%filter-map
        (lambda (e)
          (let* ([m (hashtable-ref now (%entry-id e) #f)] [have (if m (%message-tags m) '())]
                 [back (if m (filter (lambda (t) (not (member t have))) (%entry-removed e)) '())]
                 [drop (filter (lambda (t) (member t have)) (%entry-added e))])
            (and (or (pair? back) (pair? drop)) (%tag-line (%entry-id e) back drop))))
        entries))
    (values moved (%unindexed-remark unindexed))))

(define (%reason c)
  (clean-text
    (cond
      [(not (message-condition? c)) "an error"]
      [(irritants-condition? c)
       (guard (unfit [(error? unfit) (condition-message c)]) (apply format (condition-message c) (condition-irritants c)))]
      [else (condition-message c)])))

(define (%messages-text n) (if (= n 1) "1 message" (format "~a messages" n)))

(define-record-type (%work %make-work %work?)
  (sealed #t)
  (fields name doing done nothing act))

(define %told-from 50)

(define (%say-doing doing n)
  (when (> n %told-from) (ask:message (string-append (format doing (%messages-text n)) "…"))))

(define (%gone-text what)
  (if (%starts-with? what "1 ")
      (format "This ~a is no longer here" (substring what 2 (string-length what)))
      (format "None of the ~a is here any longer" what)))

(define (%unindexed-remark failure) (and failure (format "notmuch did not index it: ~a" (condition-message failure))))

(define (%joined . remarks) (%join (filter values remarks) "; "))

(define (%work! work found what entries)
  (%say-doing (%work-doing work) (length found))
  (let* ([remark ((%work-act work) found entries)] [n (hashtable-size entries)])
    (if (fx= n 0)
        (ask:message (or remark (%work-nothing work)))
        ;; The next index puts right what notmuch does not know of a move,
        ;; so a move is not taken back for want of one.
        (let* ([entries (%entry-list entries)]
               [unindexed (and (exists (lambda (e) (pair? (%entry-moves e))) entries) (%index-failure))])
          (%remember! (%work-name work) what entries)
          (ask:message (%joined (format (%work-done work) what) remark (%unindexed-remark unindexed)))))
    n))

(define (%abandon! c name what entries)
  (let ([left (and (pair? entries) (guard (c [(error? c) (%reason c)]) (%take-back! entries) #f))])
    (when left (%remember! name what entries))
    (ask:message
      (if left
          (format "Could not ~a: ~a. Part of it could not be taken back, which undo tries again: ~a" name (%reason c) left)
          (format "Could not ~a: ~a" name (%reason c))))))

;; Screens are told of every step, one that did nothing too, since what it
;; found gone or moved can still be on screen.
(define (%triage! who ids what name plan)
  (%check-ids who ids)
  (unless (string? what) (assertion-violation who "not a string" what))
  (let ([changed-messages
         (%serially
           (lambda ()
             (let ([entries (%make-entries)])
               (guard (c [(error? c) (%abandon! c name what (%entry-list entries)) #f]
                         [else (unless (fx= 0 (hashtable-size entries)) (%take-back! (%entry-list entries))) (raise c)])
                 (%require-notmuch!)
                 (let ([found (%stored ids)])
                   (cond
                     [(null? found) (ask:message (%gone-text what)) 0]
                     [else (%work! (plan found) found what entries)]))))))])
    (changed)
    changed-messages))

(define (archive ids what)
  (%triage! 'mail/store:archive ids what "archive"
    (lambda (found)
      (%make-work "archive" "Archiving ~a" "Archived ~a" "Nothing to archive"
        (lambda (found entries)
          (let ([kept (length (filter values (map (lambda (m) (%archive-message! m entries)) found)))])
            (and (fx> kept 0)
                 (format "~a ~a no other copy and ~a in the inbox" (%messages-text kept)
                   (if (fx= kept 1) "has" "have") (if (fx= kept 1) "stays" "stay")))))))))

(define (delete ids what)
  (%triage! 'mail/store:delete ids what "delete"
    (lambda (found)
      (%make-work "delete" "Deleting ~a" "Deleted ~a" "Nothing to delete"
        (lambda (found entries) (for-each (lambda (m) (%move-out! m entries 'trash #t)) found) #f)))))

(define (spam ids what)
  (%triage! 'mail/store:spam ids what "mark spam"
    (lambda (found)
      (%make-work "mark spam" "Marking ~a spam" "Marked ~a spam" "Nothing to mark spam"
        (lambda (found entries) (for-each (lambda (m) (%move-out! m entries 'spam #f)) (remp %mine? found)) #f)))))

(define (to-inbox ids what hidden?)
  (%triage! 'mail/store:to-inbox ids what "move to the inbox"
    (lambda (found)
      (%make-work "move to the inbox" "Moving ~a to the inbox" "Moved ~a to the inbox"
        (if (exists (lambda (m) (pair? (%files-in 'inbox (%message-files m)))) found)
            "Already in the inbox"
            "Nothing to move to the inbox")
        (lambda (found entries) (for-each (lambda (m) (%move-to-inbox! m entries hidden?)) found) #f)))))

;; A row shows a tag that one message of its thread has, so a toggle takes
;; it from every message when any has it.
(define (%toggle! who ids what name tag add remove)
  (%triage! who ids what name
    (lambda (found)
      (if (exists (lambda (m) (member tag (%message-tags m))) found)
          (remove (lambda (found entries) (%change-tags! found entries (list tag) '()) #f))
          (add (lambda (found entries) (%change-tags! found entries '() (list tag)) #f))))))

(define (toggle-unread ids what)
  (%toggle! 'mail/store:toggle-unread ids what "mark read or unread" "unread"
    (lambda (act) (%make-work "mark unread" "Marking ~a unread" "Marked ~a unread" "" act))
    (lambda (act) (%make-work "mark read" "Marking ~a read" "Marked ~a read" "" act))))

(define (toggle-flag ids what)
  (%toggle! 'mail/store:toggle-flag ids what "star" "flagged"
    (lambda (act) (%make-work "star" "Starring ~a" "Starred ~a" "" act))
    (lambda (act) (%make-work "unstar" "Unstarring ~a" "Unstarred ~a" "" act))))

(define (%check-tags who given)
  (unless (and (list? given) (pair? given) (for-all (lambda (t) (and (string? t) (fx> (string-length t) 0))) given))
    (assertion-violation who "not a list of tags" given)))

(define (%signed sign tags) (%replace-all (%join (map (lambda (t) (string-append sign (clean-text t))) tags) " ") "~" "~~"))

(define (add-tags ids what new-tags)
  (%check-tags 'mail/store:add-tags new-tags)
  (%triage! 'mail/store:add-tags ids what "tag"
    (lambda (found)
      (%make-work "tag" "Tagging ~a" (string-append "Tagged ~a " (%signed "+" new-tags)) "Already tagged so"
        (lambda (found entries) (%change-tags! found entries '() new-tags) #f)))))

(define (remove-tags ids what old-tags)
  (%check-tags 'mail/store:remove-tags old-tags)
  (%triage! 'mail/store:remove-tags ids what "untag"
    (lambda (found)
      (%make-work "untag" "Untagging ~a" (string-append "Untagged ~a " (%signed "-" old-tags)) "Not tagged so"
        (lambda (found entries) (%change-tags! found entries old-tags '()) #f)))))

(define (%undo-step! step)
  (let ([entries (%step-entries step)] [name (%step-name step)] [what (%step-what step)])
    (%say-doing (string-append "Undoing " name " of ~a") (length entries))
    (guard (c [(error? c) (ask:message (format "Could not undo ~a of ~a: ~a" name what (%reason c))) #f])
      (let-values ([(moved unindexed) (%take-back! entries)])
        (set! %history (cdr %history))
        (ask:message
          (%joined (format "Undid ~a of ~a" name what)
            (and (fx> moved 0) (format "~a had moved since" (%messages-text moved))) unindexed))
        (map %entry-id entries)))))

;; The history is read in the turn, so an undo takes back the changes
;; called before it, and two take back two.
(define (undo)
  (let ([ids (%serially
               (lambda ()
                 (if (null? %history)
                     (begin (ask:message "No further mail undo information") '())
                     (%undo-step! (car %history)))))])
    (unless (null? ids) (changed))
    ids))

(define (remove-from-folder! message-id role)
  (define who 'mail/store:remove-from-folder!)
  (unless (string? message-id) (assertion-violation who "not a message id" message-id))
  (%check-role who role)
  (%require-notmuch!)
  (%serially
    (lambda ()
      (let* ([found (%headers-of (list message-id) void)] [files (if (null? found) '() (%message-files (car found)))]
             [account (and (pair? files) (%file-account (car files)))])
        (unless account (error who "no message has this id in an account's folder" message-id))
        (let ([folder (%role-folder account role)])
          (unless folder (%server-folder-error who account role))
          (for-each (lambda (f) (when (string=? (%file-folder f) folder) (%with-file message-id f files (lambda (path files) (delete-file path #t))))) files)
          (%index! #f)))))
  (changed))

(define-record-type (%check %make-check check?)
  (sealed #t)
  (fields ok? text))

(define (make-check ok? text)
  (define who 'mail/store:make-check)
  (unless (boolean? ok?) (assertion-violation who "not a boolean" ok?))
  (unless (string? text) (assertion-violation who "not a string" text))
  (%make-check ok? text))

(define (%check-check who v) (unless (check? v) (assertion-violation who "not a check" v)))
(define (check-ok? v) (%check-check 'mail/store:check-ok? v) (%check-ok? v))
(define (check-text v) (%check-check 'mail/store:check-text v) (%check-text v))

(define (%right text) (%make-check #t text))
(define (%wrong text) (%make-check #f text))

(define (checks synced?)
  (let ([program (%program-check)])
    (cons program
      (if (null? (%written-entries))
          '()
          (append (%accounts-checks) (if (%check-ok? program) (%configuration-checks synced?) '()))))))

(define (%program-check)
  (let ([program (notmuch-program)])
    (if (processes:program-path program)
        (guard (c [(failed-condition? c) (%wrong (format "~a does not run: ~a" program (condition-message c)))])
          (let ([version (%trim (utf8->string (%notmuch '("--version") #f)))] [settings (%read-settings!)])
            (if (and (assoc "database.path" settings) (not (member '("built_with.sexp_queries" . "true") settings)))
                (%wrong %sexp-refusal)
                (%right (format "~a is installed" version)))))
        (%wrong (not-installed-text program "notmuch" "finds mail")))))

(define (not-installed-text program package does)
  (format "~a is not installed. It ~a; your system's ~a package has it" program does package))

(define (%accounts-checks)
  (let* ([entries (%written-entries)] [names (map car entries)])
    (cons
      (%right (if (null? (cdr names))
                  (format "init.ss names one account, ~a" (car names))
                  (format "init.ss names ~a accounts, ~a" (length names) (%join names ", "))))
      (let loop ([es entries])
        (if (null? es)
            '()
            (append
              (%filter-map
                (lambda (address)
                  (let ([other (find (lambda (e) (exists (lambda (a) (string-ci=? a address)) (%account-addresses (cdr e))))
                                     (cdr es))])
                    (and other
                         (%wrong (format "~a and ~a both have ~a; leave it in one of them" (car (car es)) (car other) address)))))
                (%account-addresses (cdr (car es))))
              (loop (cdr es))))))))

(define (%short-path path)
  (let ([home (string-append (or (getenv "HOME") "") "/")])
    (if (and (fx> (string-length home) 1) (%starts-with? path home))
        (string-append "~/" (substring path (string-length home) (string-length path)))
        path)))

;; A quoted ~ is no home folder to a shell.
(define (%shell-path path)
  (define (plain? c) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\/ #\. #\_ #\- #\+ #\@ #\, #\: #\%))))
  (let-values ([(home rest) (if (%starts-with? path "~/")
                                (values "~/" (substring path 2 (string-length path)))
                                (values "" path))])
    (if (for-all plain? (string->list rest))
        path
        (string-append home "'" (%replace-all rest "'" "'\\''") "'"))))

;; The user's, whichever file notmuch is given.
(define (configuration-file)
  (let* ([home (or (getenv "HOME") "")]
         [profile (getenv "NOTMUCH_PROFILE")]
         [xdg (string-append (or (getenv "XDG_CONFIG_HOME") (string-append home "/.config")) "/notmuch/" (or profile "default")
                "/config")])
    (cond
      [(getenv "NOTMUCH_CONFIG") => values]
      [(file-exists? xdg) xdg]
      [else (string-append home "/.notmuch-config" (if profile (string-append "." profile) ""))])))

(define (%no-configuration)
  (let ([file (configuration-file)])
    (format (if (file-exists? file) "notmuch cannot read ~a" "~a is missing") (%short-path file))))

(define (%configuration-checks synced?)
  (if (not (%setting "database.path"))
      (list (%wrong (%no-configuration)))
      (let ([file (%short-path (configuration-file))]
            [known (append (%setting-list "user.primary_email") (%setting-list "user.other_email"))])
        (append
          (list (%right (format "~a: mail is under ~a" file (%short-path (%mail-root)))))
          (%filter-map
            (lambda (address)
              (and (not (exists (lambda (k) (string-ci=? k address)) known))
                   (%wrong (format "notmuch does not know ~a as yours, so a reply to mail sent there is not from it; add it to user.other_email in ~a"
                             address file))))
            (apply append (map (lambda (e) (%account-addresses (cdr e))) (%written-entries))))
          (if (equal? (%setting "maildir.synchronize_flags") "true")
              '()
              (list (%wrong (format "notmuch's maildir.synchronize_flags is false, so read marks and stars never reach the server; set it to true in ~a"
                              file))))
          (apply append (map (lambda (e) (%folder-checks (car e) (cdr e) synced?)) (%written-entries)))))))

(define (%folder-checks name account synced?)
  (let* ([maildir (%account-maildir account)] [folder (string-append (%mail-root) "/" maildir)] [short (%short-path folder)])
    (cond
      [(char=? (string-ref maildir 0) #\~)
       (list (%wrong (format "~a: its maildir ~a starts with ~~; name the folder under ~a alone, as ~s"
                       name maildir (%short-path (%mail-root)) (path-last maildir))))]
      [(not (file-directory? folder))
       (list (%wrong (format "~a: the folder ~a is missing. Make it: mkdir -p ~a" name short (%shell-path short))))]
      [synced?
       (guard (c [(i/o-error? c)
                  (list (%wrong (format "~a: a folder cannot be read: ~a" name (apply format (condition-message c) (condition-irritants c)))))])
         (%role-checks name account folder))]
      [else (list (%right (format "~a: its folder ~a is there" name short)))])))

(define (%role-checks name account folder)
  (let* ([there (list-sort string<? (%maildir-folders folder))]
         [wrong (%filter-map
                  (lambda (r)
                    (let ([f (cdr r)])
                      (and (string? f) (not (member f there))
                           (%wrong (format "~a: it has no folder ~a for ~a. Name the right one in init.ss, as [folders [~a \"NAME\"]]. It has ~a"
                                     name f (car r) (car r) (if (null? there) "none" (%join there ", ")))))))
                  (%account-folders account))])
    (if (null? wrong) (list (%right (format "~a: each of its folders is there" name))) wrong)))

(define (%maildir-folders folder)
  (let walk ([path folder] [relative ""])
    (apply append
      (map (lambda (name)
             (let ([inner (string-append path "/" name)] [relative (string-append relative name)])
               (if (or (member name '("cur" "new" "tmp")) (not (file-directory? inner)))
                   '()
                   (append (if (file-directory? (string-append inner "/cur")) (list relative) '())
                           (walk inner (string-append relative "/"))))))
           (directory-list path)))))

(define (%warn-of-checks)
  (unless (null? (%written-entries))
    (for-each (lambda (c) (unless (%check-ok? c) (report-warning 'mail "~a" (%check-text c)))) (checks #f))))

(define (%setting-list name)
  (let ([v (%setting name)])
    (if v (filter (lambda (s) (not (string=? s ""))) (map %trim (%split v #\;))) '())))

(define (%string-index s c)
  (let ([n (string-length s)])
    (let loop ([i 0]) (cond [(fx= i n) #f] [(char=? (string-ref s i) c) i] [else (loop (fx+ i 1))]))))

(define (%string-last-index s c)
  (let loop ([i (fx- (string-length s) 1)]) (cond [(fx< i 0) #f] [(char=? (string-ref s i) c) i] [else (loop (fx- i 1))])))

(define (%find-string s part)
  (let ([n (string-length s)] [m (string-length part)])
    (let loop ([i 0])
      (cond [(fx> (fx+ i m) n) #f] [(string=? (substring s i (fx+ i m)) part) i] [else (loop (fx+ i 1))]))))

(define (%contains? s part) (and (%find-string s part) #t))

(define (%starts-with? s prefix)
  (and (fx>= (string-length s) (string-length prefix)) (string=? (substring s 0 (string-length prefix)) prefix)))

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

(define (%lines s)
  (map (lambda (l) (let ([n (string-length l)]) (if (and (fx> n 0) (char=? (string-ref l (fx- n 1)) #\return)) (substring l 0 (fx- n 1)) l)))
       (let ([parts (%split s #\newline)])
         (if (and (pair? parts) (string=? (car (last-pair parts)) "")) (reverse (cdr (reverse parts))) parts))))

(define (%words s)
  (filter (lambda (w) (not (string=? w "")))
          (let loop ([start 0] [i 0] [words '()])
            (cond
              [(fx= i (string-length s)) (reverse (cons (substring s start i) words))]
              [(char-whitespace? (string-ref s i)) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) words))]
              [else (loop start (fx+ i 1) words)]))))

(define (%join strings separator)
  (if (null? strings)
      ""
      (apply string-append (car strings) (map (lambda (s) (string-append separator s)) (cdr strings)))))

(define (%replace-all s old new)
  (let ([i (%find-string s old)])
    (if i
        (string-append (substring s 0 i) new (%replace-all (substring s (fx+ i (string-length old)) (string-length s)) old new))
        s)))

(define (%without-final-slash s)
  (let ([n (string-length s)])
    (if (and (fx> n 1) (char=? (string-ref s (fx- n 1)) #\/)) (%without-final-slash (substring s 0 (fx- n 1))) s)))

(define (%bytes-join parts)
  (let-values ([(out done) (open-bytevector-output-port)])
    (for-each (lambda (p) (put-bytevector out p)) parts)
    (done)))

(define (%filter-map f l)
  (let loop ([l l] [acc '()])
    (if (null? l) (reverse acc) (let ([v (f (car l))]) (loop (cdr l) (if v (cons v acc) acc))))))

(advice-add! plugins:configuration-loaded
  (lambda (next)
    (next)
    (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%warn-of-checks)))))))
