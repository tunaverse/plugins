#!tuna
(plugin (mail setup))
(import (buffers) (document) (views) (modes) (layout) (files) (commands) (keys) (hooks) (options) (tables) (timers) (web) (haml) (ui) (processes)
        (mail store) (mail servers) (mail accounts) (mail drives) (mail sync) (mail send) (mail parts) (mail refresher) (mail cleanup)
        (only (mail html) clean-text))

(define %self (current-owner))

(define %name "*mail accounts*")

(tables:define-table keymap "Keys in *mail accounts*. A button there does what its key does here.")

(hooks:define-hook mode-hook "Called in *mail accounts* when its mode is set.")

(modes:define-major-mode mode (parent modes:special) (lighter "Mail accounts") (keymap keymap) (hook mode-hook) (plugin-only #t))

;;; What it is made of

(define (%draw-page node view) (haml (:div.mail-accounts (views:draw-children view node))))
(define (%draw-title node view) (haml (:h1.mail-accounts-title (views:draw-children view node))))
(define (%draw-account node view) (haml (:section.mail-account (views:draw-children view node))))
(define (%draw-name node view) (haml (:h2.mail-account-name (views:draw-children view node))))
(define (%draw-about node view) (haml (:span.mail-account-about (views:draw-children view node))))
(define (%draw-field node view) (haml (:div.mail-account-field (views:draw-children view node))))
(define (%draw-label node view) (haml (:span.mail-account-label (views:draw-children view node))))
(define (%draw-value node view) (haml (:span.mail-account-value (views:draw-children view node))))
(define (%draw-text node view) (haml (:div.mail-accounts-text (views:draw-children view node))))
(define (%draw-line node view)
  (haml (:div.mail-account-line ([data-tone (symbol->string (document:node-attribute node 'tone))]) (views:draw-children view node))))
(define (%draw-buttons node view) (haml (:div.mail-account-buttons (views:draw-children view node))))
(define (%draw-hint node view) (haml (:div.mail-accounts-hint (views:draw-children view node))))
(define (%draw-bar node view)
  (haml (:progress.mail-account-progress
          ([max (number->string (document:node-attribute node 'all))] [value (number->string (document:node-attribute node 'here))]
           [aria-label "Fetched"]))))

(buffers:define-kind %page (content nodes) (draw %draw-page))
(buffers:define-kind %title (draw %draw-title))
(buffers:define-kind %account (content nodes) (draw %draw-account))
(buffers:define-kind %account-name (draw %draw-name))
(buffers:define-kind %about (inline) (draw %draw-about))
(buffers:define-kind %field (draw %draw-field))
(buffers:define-kind %label (inline) (draw %draw-label))
(buffers:define-kind %value (inline) (draw %draw-value))
(buffers:define-kind %text (draw %draw-text))
(buffers:define-kind %line (draw %draw-line))
(buffers:define-kind %buttons (draw %draw-buttons))
(buffers:define-kind %hint (draw %draw-hint))
(buffers:define-kind %bar (content atom) (draw %draw-bar) (stops none))

(commands:define-command (%press [button (ui:pushed-button)])
  "Moves point to the button and does what its key does."
  (views:set-point! (views:current) (document:node-start button))
  (commands:run (keys:lookup-in (list keymap) (document:node-attribute button 'key))))

(ui:define-button %button %press)

(define (%key name) (list (cons 'key name)))

(define-enumeration tone (ok bad check wait hint) %tones)

(define (%line-datum key its-tone text) (%line (list (cons 'key key) (cons 'tone its-tone)) text "\n"))

(define (%field-datum key label text) (%field (%key key) (%label '() label) " " (%value '() text) "\n"))

(define (%buttons-datum . keys+labels)
  (apply %buttons (%key 'buttons)
    (let loop ([rest keys+labels])
      (cons (%button (%key (car rest)) (cadr rest))
            (if (null? (cddr rest)) '("\n") (cons " " (loop (cddr rest))))))))

(define (%heading name about) (%account-name (%key 'name) name " " (%about '() about) "\n"))

;;; The card of what is being asked

(define %card #f)

(define (busy?) (and %card #t))

(define (call-with-card heading thunk)
  (unless (string? heading) (assertion-violation 'mail/setup:call-with-card "not a string" heading))
  (unless (procedure? thunk) (assertion-violation 'mail/setup:call-with-card "not a procedure" thunk))
  (when %card (error 'mail/setup:call-with-card "Another question about the accounts waits for its answer"))
  (let ([rows (list (cons 'name (%account-name (%key 'name) heading "\n")))])
    (mail/cleanup:after
      (lambda ()
        (set! %card rows)
        (%write!)
        (thunk))
      (lambda () (set! %card #f) (%write!)))))

(define (%card-row! key datum)
  (set! %card
    (if (assq key %card)
        (map (lambda (row) (if (eq? (car row) key) (cons key datum) row)) %card)
        (append %card (list (cons key datum)))))
  (%write!))

(define (card-field! key label text) (%card-row! key (%field-datum key label (clean-text text))))

(define %longest-line 1000)

(define (card-line! key its-tone text)
  (unless (and (symbol? its-tone) (enum-set-member? its-tone (enum-set-universe (%tones))))
    (assertion-violation 'mail/setup:card-line! "not a tone" its-tone))
  (%card-row! key (%line-datum key its-tone (clean-text text %longest-line))))

(define (drop-from-card! . keys)
  (set! %card (remp (lambda (row) (memq (car row) keys)) %card))
  (%write!))

;;; The page

(define %problems '())

(define %drive #f)

;; An address to the files counted in its folder, and the messages of its
;; inbox.
(define %counts (make-hashtable string-hash string=?))

(define %months '#("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))

(define (when-text seconds)
  (let* ([local (lambda (s) (time-utc->date (make-time 'time-utc 0 s)))] [d (local seconds)] [today (local (time-second (current-time)))]
         [time (format "at ~2,'0d:~2,'0d" (date-hour d) (date-minute d))])
    (if (and (= (date-year d) (date-year today)) (= (date-year-day d) (date-year-day today)))
        time
        (format "on ~a ~a ~a" (date-day d) (vector-ref %months (fx- (date-month d) 1)) time))))

(define (%failure-line failure a)
  (let ([text (mail/sync:failure-text failure)] [time (when-text (mail/sync:failure-time failure))])
    (%line-datum 'failure (tone bad)
      (if (mail/sync:failure-password? failure)
          (format "~a refused the password ~a~a. ~aSome providers end app passwords when you change your own"
            (server-host (mail/accounts:receiving a)) time (if (string=? text "") "" (string-append ": " text))
            (if (mail/sync:account-held? a) "It is not tried again until p or G. " ""))
          (format "The fetch ~a failed: ~a" time text)))))

(define (%first-fetch-lines a)
  (let* ([counts (hashtable-ref %counts (mail/accounts:address a) #f)] [all (mail/accounts:expected a)]
         [here (min all (if counts (car counts) 0))])
    (cond
      [(not (eq? (mail/sync:account-stage a) 'rest)) (list (%line-datum 'state (tone wait) "Fetching the inbox"))]
      [(not counts) (list (%line-datum 'state (tone wait) "The inbox is here. Fetching the rest"))]
      [(= all 0)
       (list (%line-datum 'state (tone wait) (format "The inbox is here, ~:d messages. Fetching the rest: ~:d so far" (cdr counts) (car counts))))]
      [else
       (list (%line-datum 'state (tone wait) (format "The inbox is here, ~:d messages. Fetching the rest: ~:d of ~:d" (cdr counts) here all))
             (%bar (list (cons 'key 'bar) (cons 'here here) (cons 'all (max all 1)))))])))

(define (%state-lines a)
  (let ([failure (mail/sync:account-failure a)] [fetched (mail/sync:account-fetched a)])
    (append
      (if failure (list (%failure-line failure a)) '())
      (cond
        [(mail/accounts:missing-folder) (if fetched (list (%line-datum 'state (tone hint) (string-append "Fetched " (when-text fetched)))) '())]
        [(and (mail/accounts:expected a) (mail/sync:account-stage a)) (%first-fetch-lines a)]
        ;; A refused password's own line says what to do.
        [(and (mail/accounts:expected a) (not (mail/sync:running?)) (not (mail/accounts:changing?)) (not (mail/sync:account-held? a)))
         (list (%line-datum 'next (tone hint) "The first fetch is not over. G goes on with it"))]
        [failure '()]
        [fetched (list (%line-datum 'state (tone ok) (string-append "Fetched " (when-text fetched))))]
        [else '()]))))

(define (%way a) (if (mail/accounts:two-way? a) "two-way" "read-only"))

(define (%added-datum a)
  (apply %account (list (cons 'key (mail/accounts:address a)) (cons 'account (mail/accounts:address a)))
    (%heading (mail/accounts:address a) (format "~a, ~a" (server-host (mail/accounts:receiving a)) (%way a)))
    (append (%state-lines a)
            (list (%buttons-datum "RET" "Inbox" "p" "Password…" "t" (if (mail/accounts:two-way? a) "Make read-only" "Make two-way…")
                    "c" "Change…" "D" "Remove…")))))

(define (%written-datum name account)
  (%account (list (cons 'key name) (cons 'account name))
    (%heading (clean-text name) (clean-text (car (mail/store:account-addresses account))))
    (%line-datum 'state (tone hint)
      (if (exists mail/accounts:set-aside? (filter (lambda (a) (mail/accounts:shares-address? a account)) (mail/accounts:all)))
          "init.ss names this account, so it is changed there. The one added here with its address is not used"
          "init.ss names this account, so it is changed there"))
    (%buttons-datum "RET" "Inbox")))

(define (%account-datums)
  (append
    (map %added-datum (mail/accounts:in-use))
    (filter values
      (map (lambda (e) (and (memq (cdr e) (mail/store:written-accounts)) (%written-datum (car e) (cdr e)))) (tables:entries mail/store:accounts)))))

(define (%folder-text)
  (string-append "Mail folder: " (clean-text (files:abbreviated-path (mail/accounts:folder)) %longest-line)
    (if (and %drive (not (mail/accounts:missing-folder)))
        (format ". ~a free on ~a" (mail/parts:size-text (mail/drives:free %drive)) (clean-text (mail/drives:mount %drive)))
        "")))

(define %keys-text
  "a adds an account. On an account: RET its inbox, p password, t two-way or read-only, c change, D remove. f mail folder, G fetch, q leave")

(define (%page-datums)
  (let ([accounts (%account-datums)] [missing (missing-programs)] [gone (mail/accounts:missing-folder)])
    (append
      (list (%title (%key 'title) "Mail accounts\n"))
      (if %card (list (apply %account (%key 'card) (map cdr %card))) '())
      (if (and (null? accounts) (not %card))
          (list (%text (%key 'none) "No account yet. Tuna needs an address and its password.\n"))
          '())
      (if gone
          (list (%line-datum 'gone (tone bad) (string-append (mail/store:not-there-text gone) " Nothing is fetched or sent back until it is")))
          '())
      (if %card '() (map (lambda (text) (%line-datum text (tone bad) (clean-text text %longest-line))) %problems))
      (cond
        [(pair? accounts)
         (append accounts
           (if (mail/accounts:folder) (list (%text (%key 'folder) (%folder-text) "\n")) '())
           (list (if (or (mail/accounts:users-folder?) (null? (mail/accounts:in-use)))
                     (%buttons-datum "a" "Add account…")
                     (%buttons-datum "a" "Add account…" "f" "Move the mail folder…"))
                 (%hint (%key 'hint) %keys-text "\n")))]
        [%card '()]
        [(pair? missing) (list (%hint (%key 'hint) "g checks again\n"))]
        [else
         (list (%buttons-datum "a" "Add account…")
               (%hint (%key 'hint) "Any provider that takes a password over IMAP and SMTP works. One that lets you in only through its own page in a browser does not.\n"))]))))

(define (%write!)
  (let ([b (buffers:find %name)])
    (when b (buffers:reconcile! b (document:token (buffers:document b) 0) (%page-datums)))
    (%watch-counts!)))

;;; What is wrong

(define %missing '())

(define (missing-programs) %missing)

(define (%read-missing)
  (append
    (apply append
      (map (lambda (program package does)
             (if (processes:program-path program) '() (list (mail/store:not-installed-text program package does))))
           (list (mail/store:notmuch-program) "mbsync" (car (mail/send:program)) "curl")
           '("notmuch" "isync" "msmtp" "curl")
           '("finds mail" "fetches mail" "sends mail" "tries a sign-in")))
    (cond [(mail/accounts:isync-problem) => list] [else '()])))

(define (%failed-user-sync)
  (let ([r (mail/sync:last-result)])
    (if (and r (eq? (mail/sync:result-status r) 'failed) (pair? (mail/store:written-accounts)) (null? (mail/accounts:in-use)))
        (list (format "The last sync failed: ~a. *mail-sync* holds all it said, and G tries again" (mail/sync:result-message r)))
        '())))

(define (%union a b) (append a (remp (lambda (text) (member text a)) b)))

(define (%synced?) (let ([r (mail/sync:last-result)]) (and r (eq? (mail/sync:result-status r) 'ok))))

(define (%read-problems!)
  (mail/accounts:prepared!)
  (set! %missing (%read-missing))
  (set! %problems
    (%union
      (if (or (null? (mail/store:written-accounts)) (pair? (mail/accounts:all))) %missing '())
      (append
        (map mail/store:check-text
          (remp mail/store:check-ok? (append (mail/store:checks (%synced?)) (mail/sync:checks) (mail/send:checks))))
        (%failed-user-sync)))))

(define (problems)
  (+ (length %problems) (if (mail/accounts:missing-folder) 1 0)
     (length (filter mail/sync:account-failure (mail/accounts:in-use)))))

(define (%read!)
  (%read-problems!)
  (when (open?)
    (set! %drive (let ([folder (mail/accounts:folder)]) (and folder (pair? (mail/accounts:in-use)) (mail/drives:of folder))))
    (%write!)))

(define %refresher (mail/refresher:make %self %read!))

(define (refresh!) (mail/refresher:refresh! %refresher))

;;; Counting what a first fetch has brought

(define %seconds-between-counts 2)

(define %counter #f)

(define (%being-counted)
  (filter (lambda (a) (and (mail/accounts:expected a) (eq? 'rest (mail/sync:account-stage a)))) (mail/accounts:in-use)))

(define (%count! a)
  (let ([address (mail/accounts:address a)])
    (hashtable-set! %counts address
      (cons (mail/accounts:files-here a)
            (let ([known (hashtable-ref %counts address #f)])
              (if known
                  (cdr known)
                  (guard (c [(mail/store:failed-condition? c) 0])
                    (mail/store:count (mail/store:role-query (mail/store:role inbox) (mail/accounts:account a)) #t))))))))

(define (%stop-counting!)
  (when %counter
    (timers:cancel! %counter)
    (set! %counter #f)))

(define (%count-all!)
  (let ([b (buffers:find %name)] [accounts (%being-counted)])
    (cond
      [(or (not b) (null? accounts)) (%stop-counting!)]
      [(views:drawn? b)
       (for-each %count! accounts)
       (%write!)])))

(define (%watch-counts!)
  (when (null? (%being-counted)) (hashtable-clear! %counts))
  (unless (or %counter (null? (%being-counted)))
    (set! %counter (call-as-owner %self (lambda () (timers:run-after 0 %count-all! %seconds-between-counts))))))

;;; The buffer

(define (open?) (and (buffers:find %name) #t))

(define (%make-buffer!)
  (let ([b (buffers:make %name (%page '()))])
    (buffers:set-silent! b #t)
    (modes:set-major-mode mode b)
    (buffers:set-read-only! b #t)
    b))

(define show!
  (case-lambda
    [() (show! layout:switch-to-buffer)]
    [(display)
     (unless (procedure? display) (assertion-violation 'mail/setup:show! "not a procedure" display))
     (let* ([made? (not (open?))] [b (or (buffers:find %name) (call-as-owner %self %make-buffer!))])
       (when made? (%write!))
       (display b)
       (refresh!))]))

(define (shown?) (let ([b (buffers:find %name)]) (and b (eq? b (views:buffer (layout:selected-view))))))

(define (%name-at view)
  (let ([doc (buffers:document (views:buffer view))])
    (let loop ([node (document:enclosing doc (views:point view))])
      (and node (or (document:node-attribute node 'account #f) (loop (document:enclosing doc (document:node-start node))))))))

(define (account-here)
  (let ([names (map (lambda (d) (cdr (assq 'account (cadr d)))) (%account-datums))])
    (or (%name-at (views:current)) (and (fx= (length names) 1) (car names))
        (error 'mail/setup:account-here "No account here"))))

(define (go-to-account! name)
  (let ([b (buffers:find %name)])
    (when b
      (let ([page (document:token (buffers:document b) 0)])
        (document:for-each-child page (fx+ (document:node-start page) 1) (fx- (document:node-end page) 1)
          (lambda (child at)
            (when (and (document:node? child) (equal? name (document:node-attribute child 'account #f)))
              (for-each (lambda (view) (views:set-point! view (buffers:stop b (document:node-start child)))) (views:showing b)))))))))

(define (%set-local-options)
  (options:set-local! files:offer-save? #f))

(hooks:add! mode-hook %set-local-options)
(hooks:add! mail/sync:account-changed %write!)
;; How much room there is, and which programs are asked for, follow the
;; accounts.
(hooks:add! mail/accounts:changed (lambda () (when (open?) (mail/refresher:request! %refresher))))
(tables:set! web:stylesheets 'mail-setup "setup.css")
