#!tuna
(import (processes) (jobs) (options) (hooks) (tables) (buffers) (ask) (plugins) (json))

(define %self (current-owner))

(options:define-option notmuch-program "notmuch" string?
  "The notmuch program run, found on the PATH when it has no /.")

(tables:define-table accounts
  "Maps an account's name, a string, to the account mail/store:account makes.")

(hooks:define-hook before-tag
  "Called with a query and its tag changes before each change of tags; an entry that raises stops the change.")

(hooks:define-hook changed
  "Called with a query matching the messages changed, after a tag change or a triage step,
or with #f after an insert, a removal from a folder or an index.")

(hooks:define-hook triaged
  "Called with the buffer, the threads and the triage procedure after a triage step.")

(hooks:define-hook thread-finders
  "Procedures of a buffer that return the threads the user means there, those the region touches, else the one at point, or #f.")

(hooks:define-hook message-finders
  "Procedures of a buffer and a position that return the message there, or #f.")

(define-enumeration role (inbox sent drafts trash spam archive) %role-set)

(define-enumeration %search-setting (oldest-first show-excluded) search-settings)

(define (search-settings? v)
  (and (enum-set? v) (enum-set-subset? v (search-settings oldest-first show-excluded))))

(define (%role? v) (and (memq v (enum-set->list (enum-set-universe (%role-set)))) #t))

(define-condition-type &failed &error %make-failed failed-condition?)

(define-record-type (%account %make-account account?)
  (sealed #t)
  (fields maildir addresses from-name folders))

(define %presets
  '((plain (inbox . "INBOX") (sent . "Sent") (drafts . "Drafts") (trash . "Trash") (spam . "Junk") (archive . "Archive"))
    (gmail (inbox . "INBOX") (sent . server) (drafts . "[Gmail]/Drafts") (trash . "[Gmail]/Trash") (spam . "[Gmail]/Spam")
           (archive . remove))))

(define (%make-checked-account maildir addresses from-name preset folders)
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
  (for-each
    (lambda (folder)
      (unless (or (symbol? (cdr folder)) (and (string? (cdr folder)) (fx> (string-length (cdr folder)) 0)))
        (assertion-violation who (format "not a folder for ~a" (car folder)) (cdr folder))))
    folders)
  (%make-account (%without-final-slash maildir) addresses from-name
    (map (lambda (preset-folder) (or (assq (car preset-folder) folders) preset-folder))
         (cdr (assq preset %presets)))))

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
       (let loop ([clauses #'(clause ...)] [seen '()] [maildir #f] [addresses #f] [from-name #'#f] [preset 'plain]
                  [folders '()])
         (if (null? clauses)
             (begin
               (unless maildir (fail "missing clause maildir" #f))
               (unless addresses (fail "missing clause addresses" #f))
               #`(%make-checked-account #,maildir (list #,@addresses) #,from-name '#,(datum->syntax #'here preset)
                   (list #,@(reverse folders))))
             (let* ([c (car clauses)] [name (name-of c)])
               (when (memq name seen) (fail "clause given twice" c))
               (let ([seen (cons name seen)])
                 (case name
                   [(maildir)
                    (syntax-case c () [(_ e) (loop (cdr clauses) seen #'e addresses from-name preset folders)]
                      [_ (fail "expected [maildir folder]" c)])]
                   [(addresses)
                    (syntax-case c () [(_ e ...) (loop (cdr clauses) seen maildir #'(e ...) from-name preset folders)])]
                   [(from-name)
                    (syntax-case c () [(_ e) (loop (cdr clauses) seen maildir addresses #'e preset folders)]
                      [_ (fail "expected [from-name name]" c)])]
                   [(preset)
                    (syntax-case c ()
                      [(_ p) (and (identifier? #'p) (memq (syntax->datum #'p) '(gmail plain)))
                       (loop (cdr clauses) seen maildir addresses from-name (syntax->datum #'p) folders)]
                      [_ (fail "expected [preset gmail] or [preset plain]" c)])]
                   [(folders)
                    (syntax-case c ()
                      [(_ fc ...)
                       (let folder-loop ([fcs #'(fc ...)] [roles '()] [made folders])
                         (if (null? fcs)
                             (loop (cdr clauses) seen maildir addresses from-name preset made)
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

(define (account-folder account role)
  (%check-account 'mail/store:account-folder account)
  (%check-role 'mail/store:account-folder role)
  (cdr (assq role (%account-folders account))))

(define (%account-entries) (tables:entries accounts))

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

(define (role-query role)
  (%check-role 'mail/store:role-query role)
  (let ([entries (%account-entries)])
    (when (null? entries) (%no-account-error 'mail/store:role-query))
    (%join (map (lambda (e) (%account-role-query (cdr e) role)) entries) " or ")))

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

(define (%failed message arguments error-output)
  (condition (%make-failed) (make-who-condition 'notmuch) (make-message-condition message)
             (make-irritants-condition (list arguments error-output))))

(define (%run arguments input)
  (let ([program (notmuch-program)])
    (guard (c [(cancelled? c) (raise c)]
              [(and (error? c) (not (processes:program-path program)))
               (raise (%failed (format "could not start ~a" program) arguments ""))])
      (processes:run program arguments input (processes:options [separate-stderr #t])))))

(define (%notmuch arguments input)
  (let-values ([(status out err) (%run arguments input)])
    (if (eqv? status 0)
        out
        (let ([error-output (utf8->string err)])
          (raise (%failed (%failure-message error-output status) arguments error-output))))))

;; notmuch reports a query its sexp parser's infix part refuses only as
;; "Syntax error in infix query", so the query alone is counted to learn
;; Xapian's reason.
(define (%reading-failure c queries)
  (if (and (failed-condition? c) (%contains? (condition-message c) "Syntax error in infix query"))
      (let ([reason (exists (lambda (q)
                              (let-values ([(status out err) (%run (list "count" "--" q) #f)])
                                (and (not (eqv? status 0)) (%failure-message (utf8->string err) status))))
                            queries)])
        (if reason
            (condition (%make-failed) (make-who-condition 'notmuch) (make-message-condition reason)
                       (make-irritants-condition (condition-irritants c)))
            c))
      c))

;; notmuch's configuration, read once and again whenever the user's
;; configuration has loaded, since every reading procedure needs the mail
;; root and the sexp check.
(define %settings #f)

(define (%read-settings!)
  (let ([pairs (%filter-map (lambda (line)
                             (let ([i (%string-index line #\=)])
                               (and i (cons (substring line 0 i) (substring line (fx+ i 1) (string-length line))))))
                           (%lines (utf8->string (%notmuch '("config" "list") #f))))])
    (set! %settings pairs)
    pairs))

(define (%setting name)
  (let ([pair (assoc name (or %settings (%read-settings!)))])
    (and pair (cdr pair))))

(define %sexp-refusal
  "notmuch was built without sexp queries (notmuch config get built_with.sexp_queries), which mail needs")

(define (%require-sexp!)
  (unless (equal? (%setting "built_with.sexp_queries") "true")
    (error 'mail %sexp-refusal)))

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

(define (%reading-query query settings)
  (let ([user (if (%all-mail? query) #f (format "(infix ~a)" (%sexp-string (%trim query))))]
        [terms (if (enum-set-member? 'show-excluded settings) '() (%exclusion-terms))])
    (cond
      [(null? terms) (or user "()")]
      [else
       (let ([not-part (format "(not (or ~a))" (%join terms " "))])
         (if user (format "(and ~a ~a)" user not-part) not-part))])))

(define (%exclude-argument settings)
  (if (enum-set-member? 'show-excluded settings) "--exclude=false" "--exclude=true"))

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
  (fields id date matched total authors subject tags query ids))

(define-record-type (%message %make-message message?)
  (sealed #t)
  (fields id date tags files parts depth matched? excluded? headers))

(define-record-type (%part %make-part part?)
  (sealed #t)
  (fields id type file-name encoded-size disposition content-id text children))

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
(define (message-id v) (%check-message 'mail/store:message-id v) (%message-id v))
(define (message-date v) (%check-message 'mail/store:message-date v) (%message-date v))
(define (message-tags v) (%check-message 'mail/store:message-tags v) (%message-tags v))
(define (message-files v) (%check-message 'mail/store:message-files v) (%message-files v))
(define (message-parts v) (%check-message 'mail/store:message-parts v) (%message-parts v))
(define (message-depth v) (%check-message 'mail/store:message-depth v) (%message-depth v))
(define (message-matched? v) (%check-message 'mail/store:message-matched? v) (%message-matched? v))
(define (message-excluded? v) (%check-message 'mail/store:message-excluded? v) (%message-excluded? v))
(define (part-id v) (%check-part 'mail/store:part-id v) (%part-id v))
(define (part-type v) (%check-part 'mail/store:part-type v) (%part-type v))
(define (part-file-name v) (%check-part 'mail/store:part-file-name v) (%part-file-name v))
(define (part-encoded-size v) (%check-part 'mail/store:part-encoded-size v) (%part-encoded-size v))
(define (part-disposition v) (%check-part 'mail/store:part-disposition v) (%part-disposition v))
(define (part-content-id v) (%check-part 'mail/store:part-content-id v) (%part-content-id v))
(define (part-text v) (%check-part 'mail/store:part-text v) (%part-text v))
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

(define (%thread-of object)
  (let* ([queries (filter string? (%strings (%field object "query")))]
         [query (if (fx= (length queries) 1)
                    (car queries)
                    (%join (map (lambda (q) (string-append "(" q ")")) queries) " or "))])
    (%make-thread (%field object "thread") (%field object "timestamp") (%field object "matched") (%field object "total")
                  (or (%field object "authors") "") (or (%field object "subject") "") (%strings (%field object "tags"))
                  query (apply append (map %query-ids queries)))))

;; notmuch prints a search as "[", one thread a line ended by ",", then
;; "]", so each line parses alone.
(define (%line-thread line)
  (let* ([s (%trim line)]
         [s (if (%starts-with? s "[") (substring s 1 (string-length s)) s)]
         [n (string-length s)]
         [s (if (and (fx> n 0) (memv (string-ref s (fx- n 1)) '(#\, #\]))) (substring s 0 (fx- n 1)) s)])
    (and (not (string=? (%trim s) "")) (%thread-of (string->json s)))))

(define (%part-of p)
  (let ([content (%field p "content")])
    (%make-part (%field p "id") (or (%field p "content-type") "") (%field p "filename") (%field p "content-length")
                (%field p "content-disposition") (%field p "content-id") (and (string? content) content)
                (if (vector? content)
                    (apply append
                      (map (lambda (child)
                             (cond
                               [(%field child "content-type") (list (%part-of child))]
                               [(%field child "body") => (lambda (body) (map %part-of (%strings body)))]
                               [else '()]))
                           (vector->list content)))
                    '()))))

(define (%in-folder? relative folder)
  (or (string=? relative folder) (%starts-with? relative (string-append folder "/"))))

(define (%hidden-file? relative)
  (exists (lambda (e)
            (exists (lambda (r) (let ([f (%role-folder (cdr e) r)]) (and f (%in-folder? relative f))))
                    '(trash spam)))
          (%account-entries)))

(define (%message-of object depth matched?)
  (let ([files (%strings (%field object "filename"))])
    (%make-message (%field object "id") (%field object "timestamp") (%strings (%field object "tags")) files
                   (map %part-of (%strings (%field object "body"))) depth matched?
                   (or (eq? (%field object "excluded") #t) (exists (lambda (f) (%hidden-file? (%file-folder f))) files))
                   (map (lambda (pair) (cons (car pair) (cdr pair))) (or (%field object "headers") '())))))

(define (%shown-messages shown matched?)
  (let walk ([trees (apply append (map %strings (%strings shown)))] [depth 0])
    (apply append
      (map (lambda (tree)
             (let ([tree (%strings tree)])
               (if (null? tree)
                   '()
                   (let ([object (car tree)])
                     (append (if (pair? object) (list (%message-of object depth (matched? object))) '())
                             (if (pair? (cdr tree)) (walk (%strings (cadr tree)) (fx+ depth 1)) '()))))))
           trees))))

(jobs:define-worker (%json-reader bytes emit)
  (import (json))
  (emit (bytevector->json bytes)))

(define (%json-of bytes) (jobs:call %json-reader bytes))

(define (%check-query who q)
  (unless (string? q) (assertion-violation who "not a query" q)))

(define (%check-settings who s)
  (unless (search-settings? s) (assertion-violation who "not search settings" s)))

(define (%stream arguments on-line)
  (unless (processes:program-path (notmuch-program))
    (raise (%failed (format "could not start ~a" (notmuch-program)) arguments "")))
  (let* ([errors '()] [waiting #f] [ended #f] [program (notmuch-program)]
         [finish (lambda (thunk) (if waiting (waiting thunk) (set! ended thunk)))]
         [process
          (processes:start program arguments
            (processes:line-receiver (lambda (line end) (unless (eof-object? line) (on-line line))))
            (lambda (status)
              (finish
                (lambda ()
                  (cond
                    [(eqv? status 0) (void)]
                    [(condition? status) (raise (%failed (format "could not start ~a" program) arguments ""))]
                    [else
                     (let ([error-output (utf8->string (%bytes-join (reverse errors)))])
                       (raise (%failed (%failure-message error-output status) arguments error-output)))]))))
            (processes:options [query-on-exit #f])
            (lambda (bytes end) (unless (eof-object? bytes) (set! errors (cons (bytevector-copy bytes) errors)))))])
    (processes:close-input! process)
    (guard (c [(cancelled? c) (processes:stop! process) (raise c)])
      (suspend (lambda (resume) (if ended (resume ended) (set! waiting resume)))))))

(define search-each
  (case-lambda
    [(query receiver) (search-each query receiver (search-settings))]
    [(query receiver settings)
     (%check-query 'mail/store:search-each query)
     (unless (procedure? receiver) (assertion-violation 'mail/store:search-each "not a procedure" receiver))
     (%check-settings 'mail/store:search-each settings)
     (%require-sexp!)
     (let ([found 0])
       (guard (c [(failed-condition? c) (raise (%reading-failure c (list query)))])
         (%stream (list "search" "--format=json" "--format-version=5" "--output=summary"
                        (if (enum-set-member? 'oldest-first settings) "--sort=oldest-first" "--sort=newest-first")
                        (%exclude-argument settings) "--query=sexp" "--" (%reading-query query settings))
           (lambda (line)
             (let ([thread (%line-thread line)])
               (when thread
                 (set! found (fx+ found 1))
                 (receiver thread))))))
       found)]))

(define search
  (case-lambda
    [(query) (search query (search-settings))]
    [(query settings)
     (%check-query 'mail/store:search query)
     (%check-settings 'mail/store:search settings)
     (let ([threads '()])
       (search-each query (lambda (t) (set! threads (cons t threads))) settings)
       (reverse threads))]))

(define count
  (case-lambda
    [(queries) (count queries (search-settings))]
    [(queries settings)
     (unless (and (list? queries) (for-all string? queries))
       (assertion-violation 'mail/store:count "not a list of queries" queries))
     (%check-settings 'mail/store:count settings)
     (if (null? queries)
         '()
         (begin
           (%require-sexp!)
           (let ([out (guard (c [(failed-condition? c) (raise (%reading-failure c queries))])
                        (%notmuch (list "count" "--batch" (%exclude-argument settings) "--query=sexp")
                          (apply string-append (map (lambda (q) (string-append (%reading-query q settings) "\n")) queries))))])
             (map string->number (filter (lambda (l) (not (string=? l ""))) (%lines (utf8->string out)))))))]))

(define (%show-sexp sexp)
  (%json-of (%notmuch (list "show" "--format=json" "--format-version=5" "--include-html" "--exclude=false" "--query=sexp"
                            "--" sexp)
                      #f)))

(define show
  (case-lambda
    [(thread-id) (show thread-id "*")]
    [(thread-id query)
     (unless (string? thread-id) (assertion-violation 'mail/store:show "not a thread id" thread-id))
     (%check-query 'mail/store:show query)
     (%require-sexp!)
     (let ([thread-sexp (format "(thread ~a)" (%sexp-string thread-id))])
       (if (%all-mail? query)
           (%shown-messages (%show-sexp thread-sexp) (lambda (object) (eq? (%field object "match") #t)))
           (let ([messages (%shown-messages
                             (guard (c [(failed-condition? c) (raise (%reading-failure c (list query)))])
                               (%show-sexp (format "(and ~a (infix ~a))" thread-sexp (%sexp-string (%trim query)))))
                             (lambda (object) (eq? (%field object "match") #t)))])
             (if (exists %message-matched? messages)
                 messages
                 (%shown-messages (%show-sexp thread-sexp) (lambda (object) #f))))))]))

(define (part-bytes message part)
  (%check-message 'mail/store:part-bytes message)
  (unless (part? part) (assertion-violation 'mail/store:part-bytes "not a part" part))
  (%require-sexp!)
  (%notmuch (list "show" "--format=raw" (format "--part=~a" (%part-id part)) "--exclude=false" "--query=sexp" "--"
                  (%ids-sexp (list (%message-id message))))
            #f))

(define (raw message)
  (%check-message 'mail/store:raw message)
  (%require-sexp!)
  (%notmuch (list "show" "--format=raw" "--exclude=false" "--query=sexp" "--" (%ids-sexp (list (%message-id message)))) #f))

(define (tags query)
  (%check-query 'mail/store:tags query)
  (%require-sexp!)
  (let ([found (guard (c [(failed-condition? c) (raise (%reading-failure c (list query)))])
                 (string->json
                   (utf8->string
                     (%notmuch (list "search" "--output=tags" "--format=json" "--exclude=false" "--query=sexp" "--"
                                     (%reading-query query (search-settings show-excluded)))
                               #f))))])
    (list-sort string<? (%strings found))))

(define (%prefix-ci? prefix s)
  (and (fx<= (string-length prefix) (string-length s))
       (string-ci=? prefix (substring s 0 (string-length prefix)))))

(define (addresses prefix)
  (unless (string? prefix) (assertion-violation 'mail/store:addresses "not a string" prefix))
  (let ([mine (%all-addresses)])
    (when (null? mine) (%no-account-error 'mail/store:addresses))
    (%require-sexp!)
    (let* ([from (format "(or ~a)" (%join (map (lambda (a) (format "(from ~a)" (%sexp-string a))) mine) " "))]
           [terms (%exclusion-terms)]
           [query (if (null? terms) from (format "(and ~a (not (or ~a)))" from (%join terms " ")))]
           [found (%strings (string->json
                              (utf8->string
                                (%notmuch (list "address" "--format=json" "--output=recipients" "--output=count"
                                                "--deduplicate=address" "--exclude=true" "--query=sexp" "--" query)
                                          #f))))]
           [prefix (%trim prefix)]
           [matching (filter (lambda (o)
                               (or (%prefix-ci? prefix (or (%field o "address") ""))
                                   (exists (lambda (word) (%prefix-ci? prefix word)) (%words (or (%field o "name") "")))))
                             found)])
      (map (lambda (o) (%field o "name-addr"))
           (list-sort (lambda (a b)
                        (let ([ca (or (%field a "count") 0)] [cb (or (%field b "count") 0)])
                          (or (> ca cb)
                              (and (= ca cb)
                                   (let ([na (or (%field a "name") "")] [nb (or (%field b "name") "")])
                                     (or (string-ci<? na nb)
                                         (and (string-ci=? na nb)
                                              (string-ci<? (or (%field a "address") "") (or (%field b "address") "")))))))))
                      matching)))))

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

(define (%reply-headers who message reply-to)
  (%check-message who message)
  (%require-sexp!)
  (let* ([reply (%json-of (%notmuch (list "reply" "--format=json" "--format-version=5" reply-to "--query=sexp" "--"
                                          (%ids-sexp (list (%message-id message))))
                                    #f))]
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
(define-record-type (%waiter %make-waiter %waiter?)
  (sealed #t)
  (fields task (mutable resume) (mutable granted?)))

(define %writer #f)
(define %waiting '())

(define (%release!)
  (if (null? %waiting)
      (set! %writer #f)
      (let ([w (car %waiting)])
        (set! %waiting (cdr %waiting))
        (%waiter-granted?-set! w #t)
        (set! %writer (%waiter-task w))
        ((%waiter-resume w) void))))

;; A main-thread task runs a winder's after at each of its pauses, so the
;; turn is released by a handler, which a stop skips; a writer a stop
;; ended so never released its turn, and the next taker passes it on.
(define (%acquire!)
  (when (and %writer (eq? (task-state %writer) 'done))
    (%release!))
  (if (not %writer)
      (set! %writer (current-task))
      (let ([w (%make-waiter (current-task) #f #f)])
        (guard (c [(cancelled? c)
                   (if (%waiter-granted? w)
                       (%release!)
                       (set! %waiting (remq w %waiting)))
                   (raise c)])
          (suspend (lambda (resume)
                     (%waiter-resume-set! w resume)
                     (set! %waiting (append %waiting (list w)))))))))

;; A before-tag entry runs inside its change's turn and may change tags
;; itself, so the turn's holder does not queue behind itself.
(define (%serially thunk)
  (if (eq? %writer (current-task))
      (thunk)
      (begin
        (%acquire!)
        (call-with-values
          (lambda () (guard (c [#t (%release!) (raise c)]) (thunk)))
          (lambda results (%release!) (apply values results))))))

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

(define (%run-before-tag query changes)
  (for-each (lambda (entry) (entry query changes)) (hooks:entries before-tag)))

(define (%tag-lines! lines)
  (unless (null? lines)
    (%notmuch '("tag" "--batch" "--query=sexp") (apply string-append lines))))

(define (tag! query changes)
  (%check-query 'mail/store:tag! query)
  (%check-changes 'mail/store:tag! changes)
  (%require-sexp!)
  (%serially
    (lambda ()
      (%run-before-tag query changes)
      (unless (null? changes)
        (%tag-lines! (list (%batch-line changes (if (%all-mail? query) "()" (format "(infix ~a)" (%sexp-string (%trim query))))))))))
  (changed query))

(define (%index-count output)
  (let ([words (%words output)])
    (let loop ([ws words])
      (cond
        [(or (null? ws) (null? (cdr ws))) 0]
        [(and (string=? (car ws) "Added") (string->number (cadr ws))) => (lambda (n) n)]
        [else (loop (cdr ws))]))))

(define (%index! hooks?)
  (%index-count (utf8->string (%notmuch (if hooks? '("new") '("new" "--no-hooks")) #f))))

(define (index!)
  (let ([added (%serially (lambda () (%index! #t)))])
    (changed #f)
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

(define (%message-id-of bytes)
  (let* ([end (%header-end bytes)]
         [header (make-bytevector end)])
    (bytevector-copy! bytes 0 header 0 end)
    (%message-id-in (%lines (utf8->string header)))))

(define (%message-id-in lines)
  (let loop ([ls lines])
    (cond
      [(null? ls) #f]
      [(%prefix-ci? "message-id:" (car ls))
       (let* ([value (apply string-append
                       (substring (car ls) 11 (string-length (car ls)))
                       (let more ([rest (cdr ls)])
                         (if (and (pair? rest) (fx> (string-length (car rest)) 0) (memv (string-ref (car rest) 0) '(#\space #\tab)))
                             (cons (car rest) (more (cdr rest)))
                             '())))]
              [open (%string-index value #\<)] [close (%string-last-index value #\>)])
         (if (and open close (fx< open close))
             (substring value (fx+ open 1) close)
             (let ([id (%trim value)]) (and (not (string=? id "")) id))))]
      [else (loop (cdr ls))])))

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
    (changed #f)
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

(define (%make-folder! folder)
  (for-each (lambda (sub)
              (let ([path (string-append (%mail-root) "/" folder sub)])
                (unless (file-directory? path) (%make-directories! path))))
            '("" "/cur" "/new" "/tmp")))

(define (%make-directories! path)
  (let-values ([(status out err) (processes:run "mkdir" (list "-p" path) #f (processes:options [separate-stderr #t]))])
    (unless (eqv? status 0) (error 'mail (%trim (utf8->string err))))))

(define (%move-file! path folder)
  (and (file-exists? path)
       (begin
         (%make-folder! folder)
         (let ([target (string-append (%mail-root) "/" folder "/cur/" (%moved-name (%base-name path)))])
           (rename-file path target)
           target))))

(define %copies 0)

;; A copy keeps its file's modification time, which mbsync with
;; CopyArrivalDate gives the server as the arrival date.
;; Chez's random starts from one seed in every process, so a name takes
;; the time to the nanosecond too, and one that exists is passed over.
(define (%copy-name folder flags)
  (set! %copies (fx+ %copies 1))
  (let* ([now (current-time)]
         [target (format "~a/~a/cur/~a.M~aC~aR~a.tuna~a" (%mail-root) folder (time-second now) (time-nanosecond now) %copies
                         (random 1000000000) flags)])
    (if (file-exists? target) (%copy-name folder flags) target)))

(define (%copy-file! path folder)
  (%make-folder! folder)
  (let* ([name (%base-name path)]
         [info (%find-string name ":2,")]
         [target (%copy-name folder (if info (substring name info (string-length name)) ":2,"))])
    (let-values ([(status out err) (processes:run "cp" (list "-p" path target) #f (processes:options [separate-stderr #t]))])
      (unless (eqv? status 0) (error 'mail (%trim (utf8->string err)))))
    target))

(define (%delete-file! path)
  (and (file-exists? path) (begin (delete-file path) #t)))

(define-record-type (%state %make-state %state?)
  (sealed #t)
  (fields id tags files from))

(define (%states ids)
  (guard (c [(and (failed-condition? c) (%starts-with? (condition-message c) "Error opening "))
             (%index! #f)
             (%read-states ids)])
    (%read-states ids)))

;; notmuch show opens a message's file for its headers, so a file mbsync
;; renamed since the last index fails the read until an index.
(define (%read-states ids)
  (apply append
    (map (lambda (run)
           (let ([shown (%json-of (%notmuch (list "show" "--format=json" "--format-version=5" "--body=false" "--entire-thread=false"
                                                  "--exclude=false" "--query=sexp" "--" (%ids-sexp run))
                                            #f))])
             (let walk ([trees (apply append (map %strings (%strings shown)))])
               (apply append
                 (map (lambda (tree)
                        (let ([tree (%strings tree)])
                          (append
                            (if (and (pair? tree) (pair? (car tree)))
                                (let ([o (car tree)])
                                  (list (%make-state (%field o "id") (%strings (%field o "tags")) (%strings (%field o "filename"))
                                                     (let ([h (%field o "headers")]) (and h (%field h "From"))))))
                                '())
                            (if (and (pair? tree) (pair? (cdr tree))) (walk (%strings (cadr tree))) '()))))
                      trees)))))
         (%id-runs ids))))

(define (%file-in folder files)
  (find (lambda (f) (string=? (%file-folder f) folder)) files))

(define (%file-under folder files)
  (find (lambda (f) (%in-folder? (%file-folder f) folder)) files))

(define (%inbox-file files)
  (find (lambda (f) (let ([a (%file-account f)]) (and a (string=? (%file-folder f) (%role-folder a 'inbox))))) files))

(define (%kept-file? f)
  (let ([a (%file-account f)])
    (and a
         (not (exists (lambda (r) (let ([folder (%role-folder a r)]) (and folder (%in-folder? (%file-folder f) folder))))
                      '(drafts trash spam))))))

(define (%primary-file files)
  (or (%inbox-file files) (find %kept-file? files)))

(define-record-type (%move %make-move %move?)
  (sealed #t)
  (fields kind from to))

(define-record-type (%entry %make-entry %entry?)
  (sealed #t)
  (fields id (mutable moves) (mutable removed) (mutable added)))

(define-record-type (%step %make-step %step?)
  (sealed #t)
  (fields name count query entries))

(define %histories (make-eq-hashtable))

(define (%forget-history! buffer) (hashtable-delete! %histories buffer))

(define (threads-at buffer)
  (unless (buffers:buffer? buffer) (assertion-violation 'mail/store:threads-at "not a buffer" buffer))
  (or (exists (lambda (entry) (entry buffer)) (hooks:entries thread-finders)) '()))

(define (message-at buffer position)
  (unless (buffers:buffer? buffer) (assertion-violation 'mail/store:message-at "not a buffer" buffer))
  (unless (and (fixnum? position) (fx>= position 0)) (assertion-violation 'mail/store:message-at "not a position" position))
  (exists (lambda (entry) (entry buffer position)) (hooks:entries message-finders)))

(define (%threads-word n) (if (fx= n 1) "1 thread" (format "~a threads" n)))

(define (%threads-query threads)
  (if (fx= (length threads) 1)
      (%thread-query (car threads))
      (%join (map (lambda (t) (string-append "(" (%thread-query t) ")")) threads) " or ")))

(define (%make-entries) (make-hashtable string-hash string=?))

(define (%entry-list entries) (vector->list (hashtable-values entries)))

(define (%entry-for entries id)
  (or (hashtable-ref entries id #f)
      (let ([e (%make-entry id '() '() '())])
        (hashtable-set! entries id e)
        e)))

(define (%note-move! entries id move)
  (let ([e (%entry-for entries id)]) (%entry-moves-set! e (cons move (%entry-moves e)))))

;; A rename that finds its file gone, as when mbsync renamed it meanwhile,
;; indexes, finds the message's file in the same folder again and tries
;; once more.
(define (%move-from! entries id path from to)
  (or (let ([moved (%move-file! path to)])
        (and moved (begin (%note-move! entries id (%make-move 'move from to)) #t)))
      (begin
        (%index! #f)
        (let* ([state (find (lambda (s) (string=? (%state-id s) id)) (%states (list id)))]
               [again (and state (%file-in from (%state-files state)))])
          (and again (%move-file! again to) (begin (%note-move! entries id (%make-move 'move from to)) #t))))))

;; A deletion that finds its file gone does the same, since mbsync renames
;; a file whose flags the server changed.
(define (%delete-from! id path folder)
  (or (%delete-file! path)
      (begin
        (%index! #f)
        (let* ([state (find (lambda (s) (string=? (%state-id s) id)) (%states (list id)))]
               [again (and state (%file-in folder (%state-files state)))])
          (and again (%delete-file! again))))))

(define (%archive-moves! states entries back?)
  (let ([kept 0])
    (for-each
      (lambda (s)
        (let ([files (%state-files s)] [id (%state-id s)])
          (if back?
              (unless (%inbox-file files)
                (let* ([source (find (lambda (f)
                                       (let ([a (%file-account f)])
                                         (and a (%role-folder a 'archive) (string=? (%file-folder f) (%role-folder a 'archive)))))
                                     files)]
                       [source-account (and source (%file-account source))]
                       [remove-account (and (not source)
                                            (find (lambda (f)
                                                    (let ([a (%file-account f)]) (and a (not (%role-folder a 'archive)) (%kept-file? f))))
                                                  files))])
                  (cond
                    [source (%move-from! entries id source (%file-folder source) (%role-folder source-account 'inbox))]
                    [remove-account
                     (let ([inbox (%role-folder (%file-account remove-account) 'inbox)])
                       (%copy-file! remove-account inbox)
                       (%note-move! entries id (%make-move 'copy #f inbox)))])))
              (let ([inbox (%inbox-file files)])
                (when inbox
                  (let* ([a (%file-account inbox)] [archive (%role-folder a 'archive)] [from (%file-folder inbox)])
                    (if archive
                        (%move-from! entries id inbox from archive)
                        (if (exists (lambda (f) (and (not (string=? f inbox)) (%kept-file? f))) files)
                            (when (%delete-from! id inbox from) (%note-move! entries id (%make-move 'delete from #f)))
                            (set! kept (fx+ kept 1))))))))))
      states)
    kept))

(define (%folder-moves! states entries role back? only)
  (for-each
    (lambda (s)
      (let ([files (%state-files s)] [id (%state-id s)])
        (if back?
            (unless (%inbox-file files)
              (let ([source (find (lambda (f) (let ([a (%file-account f)]) (and a (%in-folder? (%file-folder f) (%role-folder a role))))) files)])
                (when source
                  (%move-from! entries id source (%file-folder source) (%role-folder (%file-account source) 'inbox)))))
            (when (only s)
              (let ([primary (%primary-file files)])
                (when primary
                  (%move-from! entries id primary (%file-folder primary) (%role-folder (%file-account primary) role))))))))
    states))

(define (%mine? state)
  (let ([from (%state-from state)])
    (and from (exists (lambda (a) (string-ci=? a (%address-of from))) (%all-addresses)))))

(define (%tag-changes! states entries removed added)
  (let ([lines
         (%filter-map
           (lambda (s)
             (let* ([have (%state-tags s)]
                    [gone (filter (lambda (t) (member t have)) removed)]
                    [new (filter (lambda (t) (not (member t have))) added)])
               (and (or (pair? gone) (pair? new))
                    (let ([e (%entry-for entries (%state-id s))])
                      (%entry-removed-set! e (append (%entry-removed e) gone))
                      (%entry-added-set! e (append (%entry-added e) new))
                      (%batch-line (append (map (lambda (t) (string-append "+" t)) new) (map (lambda (t) (string-append "-" t)) gone))
                                   (%ids-sexp (list (%state-id s))))))))
           states)])
    (%tag-lines! lines)))

;; Only what the step did and what still stands is taken back, so a
;; change a sync or another buffer made since is kept: a file still in
;; the folder its move put it in goes back, a deleted inbox file comes
;; back as a copy of a file outside drafts, trash and spam, and only the
;; tags the step changed are changed back.
(define (%take-back! entries)
  (unless (null? entries)
    (%index! #f)
    (let ([states (make-hashtable string-hash string=?)] [lines '()])
      (for-each (lambda (s) (hashtable-set! states (%state-id s) s)) (%states (map %entry-id entries)))
      (for-each
        (lambda (e)
          (let ([state (hashtable-ref states (%entry-id e) #f)])
            (when state
              (for-each
                (lambda (move)
                  (let ([files (%state-files state)])
                    (case (%move-kind move)
                      [(move)
                       (let ([there (%file-in (%move-to move) files)])
                         (when there (%move-file! there (%move-from move))))]
                      [(delete)
                       (unless (%file-in (%move-from move) files)
                         (let ([source (find %kept-file? files)])
                           (when source (%copy-file! source (%move-from move)))))]
                      [(copy)
                       (let ([there (%file-in (%move-to move) files)])
                         (when there (%delete-file! there)))])))
                (%entry-moves e))
              (let* ([have (%state-tags state)]
                     [back (filter (lambda (t) (not (member t have))) (%entry-removed e))]
                     [drop (filter (lambda (t) (member t have)) (%entry-added e))])
                (when (or (pair? back) (pair? drop))
                  (set! lines (cons (%batch-line (append (map (lambda (t) (string-append "+" t)) back)
                                                         (map (lambda (t) (string-append "-" t)) drop))
                                                 (%ids-sexp (list (%entry-id e))))
                                    lines)))))))
        entries)
      (%tag-lines! (reverse lines))
      (%index! #f))))

(define (%triage! who name buffer procedure act)
  (unless (buffers:buffer? buffer) (assertion-violation who "not a buffer" buffer))
  (let ([threads (threads-at buffer)])
    (when (null? threads) (error who "No thread here"))
    (%require-sexp!)
    (let* ([query (%threads-query threads)] [entries (%make-entries)]
           [said
            (%serially
              (lambda ()
                (guard (c [(error? c)
                           (%take-back! (%entry-list entries))
                           (ask:message (format "Could not ~a: ~a" name (if (message-condition? c) (condition-message c) "error")))
                           #f]
                          [else (%take-back! (%entry-list entries)) (raise c)])
                  (let-values ([(text step-name)
                                (act (%states (apply append (map %thread-ids threads))) entries (length threads))])
                    (%index! #f)
                    (hashtable-update! %histories buffer
                      (lambda (steps) (cons (%make-step step-name (length threads) query (%entry-list entries)) steps))
                      '())
                    text))))])
      (when said
        (ask:message said)
        (changed query)
        (triaged buffer threads procedure)))))

(define (%back-to-inbox! who buffer procedure move!)
  (%triage! who "move to the inbox" buffer procedure
    (lambda (states entries n)
      (move! states entries)
      (values (format "Moved ~a to the inbox" (%threads-word n)) "move to the inbox"))))

(define (archive buffer)
  (%triage! 'mail/store:archive "archive" buffer archive
    (lambda (states entries n)
      (let ([kept (%archive-moves! states entries #f)])
        (values
          (cond
            [(fx= kept 0) (format "Archived ~a" (%threads-word n))]
            [(fx= kept 1) (format "Archived ~a; 1 message has no other copy and stays in the inbox" (%threads-word n))]
            [else (format "Archived ~a; ~a messages have no other copy and stay in the inbox" (%threads-word n) kept)])
          "archive")))))

(define (unarchive buffer)
  (%back-to-inbox! 'mail/store:unarchive buffer unarchive (lambda (states entries) (%archive-moves! states entries #t))))

(define (delete buffer)
  (%triage! 'mail/store:delete "delete" buffer delete
    (lambda (states entries n)
      (%folder-moves! states entries 'trash #f (lambda (s) #t))
      (values (format "Deleted ~a" (%threads-word n)) "delete"))))

(define (undelete buffer)
  (%back-to-inbox! 'mail/store:undelete buffer undelete
    (lambda (states entries) (%folder-moves! states entries 'trash #t (lambda (s) #t)))))

(define (spam buffer)
  (%triage! 'mail/store:spam "mark spam" buffer spam
    (lambda (states entries n)
      (%folder-moves! states entries 'spam #f (lambda (s) (not (%mine? s))))
      (values (format "Marked ~a spam" (%threads-word n)) "mark spam"))))

(define (unspam buffer)
  (%back-to-inbox! 'mail/store:unspam buffer unspam
    (lambda (states entries) (%folder-moves! states entries 'spam #t (lambda (s) #t)))))

(define (%toggle! who name buffer procedure tag on-word off-word on-name off-name)
  (%triage! who name buffer procedure
    (lambda (states entries n)
      (let ([on? (exists (lambda (s) (not (member tag (%state-tags s)))) states)])
        (%run-before-tag (%threads-query (threads-at buffer)) (list (string-append (if on? "+" "-") tag)))
        (if on?
            (%tag-changes! states entries '() (list tag))
            (%tag-changes! states entries (list tag) '()))
        (values (format (if on? on-word off-word) (%threads-word n)) (if on? on-name off-name))))))

(define (toggle-unread buffer)
  (%toggle! 'mail/store:toggle-unread "mark unread" buffer toggle-unread "unread" "Marked ~a unread" "Marked ~a read"
    "mark unread" "mark read"))

(define (toggle-flag buffer)
  (%toggle! 'mail/store:toggle-flag "flag" buffer toggle-flag "flagged" "Flagged ~a" "Unflagged ~a" "flag" "unflag"))

(define (%check-tags who given)
  (unless (and (list? given) (pair? given) (for-all (lambda (t) (and (string? t) (fx> (string-length t) 0))) given))
    (assertion-violation who "not a list of tags" given)))

(define (add-tags buffer new-tags)
  (%check-tags 'mail/store:add-tags new-tags)
  (%triage! 'mail/store:add-tags "tag" buffer add-tags
    (lambda (states entries n)
      (%run-before-tag (%threads-query (threads-at buffer)) (map (lambda (t) (string-append "+" t)) new-tags))
      (%tag-changes! states entries '() new-tags)
      (values (format "Tagged ~a ~a" (%threads-word n) (%join (map (lambda (t) (string-append "+" t)) new-tags) " "))
              "tag"))))

(define (remove-tags buffer old-tags)
  (%check-tags 'mail/store:remove-tags old-tags)
  (%triage! 'mail/store:remove-tags "untag" buffer remove-tags
    (lambda (states entries n)
      (%run-before-tag (%threads-query (threads-at buffer)) (map (lambda (t) (string-append "-" t)) old-tags))
      (%tag-changes! states entries old-tags '())
      (values (format "Untagged ~a ~a" (%threads-word n) (%join (map (lambda (t) (string-append "-" t)) old-tags) " "))
              "untag"))))

(define (undo buffer)
  (unless (buffers:buffer? buffer) (assertion-violation 'mail/store:undo "not a buffer" buffer))
  (let ([steps (hashtable-ref %histories buffer '())])
    (when (null? steps) (error 'mail/store:undo "No further mail undo information"))
    (let ([step (car steps)])
      (%require-sexp!)
      (%serially
        (lambda ()
          (%take-back! (%step-entries step))
          (hashtable-set! %histories buffer (cdr steps))))
      (ask:message (format "Undid ~a of ~a" (%step-name step) (%threads-word (%step-count step))))
      (changed (%step-query step)))))

(define (remove-from-folder! message-id role)
  (define who 'mail/store:remove-from-folder!)
  (unless (string? message-id) (assertion-violation who "not a message id" message-id))
  (%check-role who role)
  (%require-sexp!)
  (%serially
    (lambda ()
      (let* ([states (%states (list message-id))] [files (if (null? states) '() (%state-files (car states)))]
             [account (and (pair? files) (%file-account (car files)))])
        (unless account (error who "no message has this id in an account's folder" message-id))
        (let ([folder (%role-folder account role)])
          (unless folder (%server-folder-error who account role))
          (for-each (lambda (f) (when (string=? (%file-folder f) folder) (%delete-from! message-id f folder))) files)
          (%index! #f)))))
  (changed #f))

(define (%check-configuration)
  (let ([entries (%account-entries)])
    (unless (null? entries)
      (guard (c [(cancelled? c) (raise c)]
                [(failed-condition? c) (report-warning 'mail "~a" (condition-message c))])
        (%read-settings!)
        (unless (equal? (%setting "built_with.sexp_queries") "true")
          (report-warning 'mail "~a" %sexp-refusal))
        (let ([known (map string-downcase
                          (append (%setting-list "user.primary_email") (%setting-list "user.other_email")))])
          (for-each
            (lambda (address)
              (unless (member (string-downcase address) known)
                (report-warning 'mail
                  "~a is not in notmuch's user.primary_email or user.other_email, so a reply to mail sent there will not be from it"
                  address)))
            (%all-addresses)))
        (let loop ([es entries])
          (unless (null? es)
            (for-each
              (lambda (address)
                (let ([other (find (lambda (e) (exists (lambda (a) (string-ci=? a address)) (%account-addresses (cdr e)))) (cdr es))])
                  (when other
                    (report-warning 'mail "~a and ~a both have ~a" (car (car es)) (car other) address))))
              (%account-addresses (cdr (car es))))
            (loop (cdr es))))
        (for-each
          (lambda (e)
            (unless (file-directory? (string-append (%mail-root) "/" (%account-maildir (cdr e))))
              (report-warning 'mail "no folder ~a under ~a" (%account-maildir (cdr e)) (%mail-root))))
          entries)
        (unless (equal? (%setting "maildir.synchronize_flags") "true")
          (report-warning 'mail "notmuch's maildir.synchronize_flags is false, so read and flagged marks never reach the server"))))))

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

(hooks:add! buffers:killed %forget-history!)

(advice-add! plugins:configuration-loaded
  (lambda (next)
    (next)
    (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%check-configuration)))))))
