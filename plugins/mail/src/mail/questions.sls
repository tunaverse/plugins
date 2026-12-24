#!tuna
(plugin (mail questions))
(import (ask) (files) (paths) (tables)
        (mail store) (mail servers) (mail accounts) (mail sign-in) (mail drives) (mail send) (mail parts) (mail setup) (mail cleanup)
        (only (mail html) clean-text))

(define %self (current-owner))

;; A history would be on the disk before the last answer, and after a quit.
(define (%ask question initial) (clean-text (ask:line-with-history question initial #f)))

(define (%quit) (raise (make-cancelled 'quit)))

;;; Servers

(define (%server-text s)
  (format "~a, port ~a, ~a" (server-host s) (server-port s) (if (eq? (server-security s) 'starttls) "STARTTLS" "TLS")))

(define (%show-servers! receiving sending)
  (mail/setup:card-field! 'receiving "Receiving" (%server-text receiving))
  (mail/setup:card-field! 'sending "Sending" (%server-text sending)))

(define (find-servers domain)
  (suspend (lambda (resume) (look-up-servers domain (lambda (found) (resume (lambda () found)))))))

(define (%same-port? s sending?) (fx= (server-port s) (if sending? 465 993)))

(define (%typed-form s sending?)
  (if (%same-port? s sending?) (server-host s) (format "~a:~a" (server-host s) (server-port s))))

(define (%read-server! key label question initial sending? user)
  (let loop ([initial initial])
    (mail/setup:card-field! key label "")
    (let* ([text (%ask question initial)] [server (typed-server text sending? user)])
      (mail/setup:drop-from-card! 'why)
      (if server
          (begin (mail/setup:card-field! key label (%server-text server)) server)
          (begin
            (mail/setup:card-line! 'why (mail/setup:tone bad) (format "~a is not a server's name, such as ~a.home.example or ~a.home.example:~a" (if (string=? text "") "That" text)
                                               (if sending? "smtp" "imap") (if sending? "smtp" "imap") (if sending? 587 993)))
            (loop text))))))

(define (%read-servers! receiving-text sending-text receiving-user sending-user)
  (mail/setup:drop-from-card! 'receiving 'sending 'vouched 'browser)
  (let* ([receiving (%read-server! 'receiving "Receiving" "Receiving server: " receiving-text #f receiving-user)]
         [sending (%read-server! 'sending "Sending" "Sending server: " (or sending-text (server-host receiving)) #t sending-user)])
    (mail/setup:drop-from-card! 'nothing)
    (values receiving sending)))

(define (%same-place? a b) (and (string=? (server-host a) (server-host b)) (fx= (server-port a) (server-port b))))

;; The text offered names no encryption, so one taken as it stands is the
;; server that was there.
(define (%change-servers! receiving sending)
  (let-values ([(new-receiving new-sending)
                (%read-servers! (%typed-form receiving #f) (%typed-form sending #t) (server-user receiving) (server-user sending))])
    (let ([kept (lambda (old new) (if (%same-place? old new) old new))])
      (%show-servers! (kept receiving new-receiving) (kept sending new-sending))
      (values (kept receiving new-receiving) (kept sending new-sending)))))

(define %check-the-name "DNS can be forged. Your password goes to them, so check that you know the name")

;; Only a file over HTTPS, or a server inside the domain, cannot have been
;; named by someone on the way.
(define (%show-vouched! found domain)
  (let ([provider (finding-provider found)])
    (cond
      [provider
       (mail/setup:card-line! 'vouched (mail/setup:tone check)
         (format "The mail of ~a goes to ~a, which names these servers. DNS says so, and ~a" domain provider %check-the-name))]
      [(eq? (finding-named-by found) 'dns)
       (mail/setup:card-line! 'vouched (mail/setup:tone check) (format "The DNS of ~a names these servers, and ~a" domain %check-the-name))]
      [(finding-takes-password? found)
       (mail/setup:card-line! 'vouched (mail/setup:tone ok)
         (format (if (eq? (finding-named-by found) 'list) "Mozilla's list names these servers for ~a" "~a names these servers itself") domain))])
    (unless (finding-takes-password? found)
      (mail/setup:card-line! 'browser (mail/setup:tone bad)
        (format "~a says its servers let you in only through a page in the browser, which Tuna cannot do. If your provider gives app passwords, one may still work"
          (cond [provider => values] [(eq? (finding-named-by found) 'list) (format "Mozilla's list, asked about ~a," domain)] [else domain]))))))

(define (%choose-servers! domain look)
  (let ([found (look)])
    (mail/setup:drop-from-card! 'looking 'offline)
    (cond
      [(finding? found)
       (let ([receiving (finding-receiving found)] [sending (finding-sending found)])
         (%show-servers! receiving sending)
         (%show-vouched! found domain)
         (if (ask:y-or-n? "Use these servers? ")
             (begin (mail/setup:drop-from-card! 'vouched 'browser) (values receiving sending))
             (%change-servers! receiving sending)))]
      [(nothing-found-offline? found)
       (mail/setup:card-line! 'offline (mail/setup:tone bad) (format "No network: the servers of ~a could not be looked up" domain))
       (case (ask:multiple-choice "Now? "
               (list (ask:option "t" "try again" 'again) (ask:option "s" "type the servers" 'servers) (ask:option "q" "quit" 'quit)))
         [(again) (mail/setup:drop-from-card! 'offline) (%choose-servers! domain (lambda () (%look! domain) (find-servers domain)))]
         [(servers) (mail/setup:drop-from-card! 'offline) (%read-servers! (string-append "imap." domain) #f 'whole 'whole)]
         [else (%quit)])]
      [else
       (mail/setup:card-line! 'nothing (mail/setup:tone hint)
         (format "Nothing says which servers ~a uses. Your provider's help pages do, under IMAP and SMTP" domain))
       (%read-servers! (or (nothing-found-mail-host found) (string-append "imap." domain)) #f 'whole 'whole)])))

(define (%look! domain) (mail/setup:card-line! 'looking (mail/setup:tone wait) (format "Looking up the servers of ~a…" domain)))

;;; Signing in

(define %app-passwords
  "Many providers want an app password here, made on their own pages, above all when you sign in with two factors")

(define (%refusal-line refusal first?)
  (string-append (mail/sign-in:refusal-text refusal)
    (if first?
        (case (mail/sign-in:refusal-reason refusal)
          [(certificate) ". The password was not sent"]
          [(not-found) ". Is this computer on the network?"]
          [else ""])
        "")))

(define (%show-refusals! refusals)
  (let ([reasons (map mail/sign-in:refusal-reason refusals)])
    (let loop ([keys '(refused refused-too)] [refusals refusals] [said '()])
      (unless (null? refusals)
        (let ([reason (mail/sign-in:refusal-reason (car refusals))])
          (mail/setup:card-line! (car keys) (mail/setup:tone bad) (%refusal-line (car refusals) (not (memq reason said))))
          (loop (cdr keys) (cdr refusals) (cons reason said)))))
    (when (memq 'password reasons) (mail/setup:card-line! 'app-passwords (mail/setup:tone hint) %app-passwords))
    (ask:multiple-choice "Now? "
      (append
        (cond
          [(memq 'password reasons) (list (ask:option "p" "password again" 'password) (ask:option "u" "user name" 'user))]
          [(memq 'no-password reasons) '()]
          [else (list (ask:option "t" "try again" 'again))])
        (list (ask:option "s" (if (memq 'password reasons) "servers" "change the servers") 'servers) (ask:option "q" "quit" 'quit))))))

(define (%with-user server user) (make-server (server-host server) (server-port server) (server-security server) user))

(define (%read-user initial)
  (let loop ([initial initial])
    (let ([user (%ask "User name: " initial)])
      (mail/setup:drop-from-card! 'why)
      (cond
        [(user-name? user) user]
        [else
         (mail/setup:card-line! 'why (mail/setup:tone bad) "A user name has no spaces, quotes, colons, semicolons or backslashes")
         (loop user)]))))

;; The password is in this task's hands alone until the caller keeps it.
(define (%sign-in! address receiving sending)
  (let try ([receiving receiving] [sending sending] [typed #f])
    (let ([password (or typed (ask:password "Password: "))])
      (mail/setup:card-line! 'signing (mail/setup:tone wait) (format "Signing in to ~a and ~a…" (server-host receiving) (server-host sending)))
      (let-values ([(received sent mailbox) (mail/sign-in:try receiving sending address password)])
        (mail/setup:drop-from-card! 'signing)
        (if mailbox
            (begin
              (mail/setup:card-line! 'signed-in (mail/setup:tone ok) (format "Signed in to ~a and ~a" (server-host receiving) (server-host sending)))
              (values receiving sending password mailbox))
            (let ([next (%show-refusals! (filter values (list received sent)))])
              (mail/setup:drop-from-card! 'refused 'refused-too 'app-passwords)
              (case next
                [(password) (try receiving sending #f)]
                [(again) (try receiving sending password)]
                [(user)
                 (let ([user (%read-user (server-login (if received receiving sending) address))])
                   (try (if received (%with-user receiving user) receiving) (if sent (%with-user sending user) sending) password))]
                [(servers)
                 (let-values ([(receiving sending) (%change-servers! receiving sending)])
                   (try receiving sending #f))]
                [else (%quit)])))))))

;;; Folders

(define (%home-mail) (files:expanded-path "~/Mail"))

(define (%room-text drive needed)
  (string-append (mail/parts:size-text (mail/drives:free drive)) " free" (if (< (mail/drives:free drive) needed) ", too small" "")))

(define (%folder-choices needed without)
  (let ([others (mail/drives:others)])
    (append
      (filter (lambda (choice) (not (equal? (vector-ref choice 1) without)))
        (map (lambda (path drive) (vector (files:abbreviated-path path) path (if drive (%room-text drive needed) "")))
             (cons (%home-mail) (map (lambda (d) (string-append (mail/drives:own-folder d) "/Mail")) others))
             (cons (mail/drives:of (%home-mail)) others)))
      (list (vector "Another folder…" #f "")))))

(define (%without-final-slash path)
  (let ([n (string-length path)]) (if (and (fx> n 1) (char=? (string-ref path (fx- n 1)) #\/)) (%without-final-slash (substring path 0 (fx- n 1))) path)))

(define (%folder-problem folder)
  (cond
    [(not (string=? (paths:computer folder) "/")) "The mail folder is on this computer"]
    [(exists (lambda (c) (eq? (char-general-category c) 'Cc)) (string->list folder)) "A folder's name has no line breaks"]
    [(not (mail/drives:writable? folder)) (format "You may not write in ~a" (files:abbreviated-path folder))]
    [else #f]))

(define (%read-folder question choices)
  (or (ask:choice question choices)
      (%without-final-slash (files:expanded-path (ask:new-file-name question (files:expanded-path "~/") "Mail")))))

(define (%folder-needed?)
  (let ([folder (mail/accounts:folder)])
    (not (or (mail/accounts:users-folder?) (and folder (or (pair? (mail/accounts:all)) (file-directory? folder)))))))

;; Mail that is there is a copy kept from before, or the user's own; a
;; folder of other things would be read whole for messages.
(define (%choose-folder! mailbox)
  (let ([choices (%folder-choices (+ mail/accounts:least-room (or (mail/sign-in:mailbox-bytes mailbox) 0)) #f)])
    (let loop ()
      (let* ([folder (begin (mail/setup:card-field! 'folder "Mail folder" "") (%read-folder "Keep mail in: " choices))]
             [short (files:abbreviated-path folder)])
        (mail/setup:drop-from-card! 'why)
        (cond
          [(%folder-problem folder) => (lambda (why) (mail/setup:card-line! 'why (mail/setup:tone bad) why) (loop))]
          [else
           (case (mail/accounts:contents folder)
             [(other)
              (mail/setup:card-line! 'why (mail/setup:tone bad) (format "~a holds other things than mail. Name a new folder in it" short))
              (loop)]
             [(unreadable) (mail/setup:card-line! 'why (mail/setup:tone bad) (string-append short " cannot be read")) (loop)]
             [else (mail/setup:card-field! 'folder "Mail folder" short) folder])])))))

;;; Adding

(define (%refuse who text) (error who text))

(define (%check-ready! who)
  (mail/setup:refresh!)
  (let ([missing (mail/setup:missing-programs)])
    (unless (null? missing) (%refuse who (car missing))))
  (let ([gone (mail/accounts:missing-folder)])
    (when gone (%refuse who (mail/store:not-there-text gone)))))

(define (%read-address!)
  (let loop ([initial #f])
    (mail/setup:card-field! 'address "Address" "")
    (let ([text (%ask "Address: " initial)])
      (mail/setup:drop-from-card! 'why)
      (let-values ([(address why) (mail/accounts:read-address text #f)])
        (if address
            (begin (mail/setup:card-field! 'address "Address" address) address)
            (begin (mail/setup:card-line! 'why (mail/setup:tone bad) why) (loop text)))))))

(define (%last-name) (let ([all (mail/accounts:all)]) (and (pair? all) (mail/accounts:name (car (last-pair all))))))

(define (%size-text mailbox)
  (let ([messages (mail/sign-in:mailbox-messages mailbox)] [bytes (mail/sign-in:mailbox-bytes mailbox)])
    (if messages
        (string-append (format "~:d messages" messages) (if bytes (string-append ", " (mail/parts:size-text bytes)) ""))
        "The server did not say how much in time")))

(define %ways "Read-only copies your mail here and changes nothing on the server. Two-way also sends back what you read, star, archive and delete.")

(define (%read-way)
  (ask:multiple-choice "How? " (list (ask:option "r" "read-only" #f) (ask:option "t" "two-way" #t))))

;; What was read, archived or deleted in a copy kept from before would go
;; to the server with the first fetch, as if it had been done today.
(define (%way! kept?)
  (mail/setup:card-line! 'ways (mail/setup:tone hint) %ways)
  (let ([two-way? (%read-way)])
    (if (and two-way? kept?
             (not (ask:y-or-n? "Mail of this address is here from before. What was read, archived or deleted in it goes to the server at the next fetch. Make it two-way? ")))
        (%way! kept?)
        two-way?)))

(define (%start task) (call-as-owner %self (lambda () (spawn-task (lambda (restore) (guard (c [(not (cancelled? c)) (lambda () (raise c))]) (let ([v (task)]) (lambda () v))))))))

(define (%result task)
  (let-values ([(how detail) (join-task task)])
    (if (eq? how 'returned) ((car detail)) (raise (make-cancelled how)))))

(define (add!)
  (define who 'mail:add-account)
  (%check-ready! who)
  (let ([added
         (mail/setup:call-with-card "New account"
           (lambda ()
             (let* ([address (%read-address!)] [domain (mail/accounts:domain address)] [lookup #f])
               (mail/cleanup:after
                 (lambda ()
                   (mail/setup:card-field! 'person "Your name" "")
                   (%look! domain)
                   (set! lookup
                     (%start (lambda ()
                               (let ([found (find-servers domain)])
                                 (when (mail/setup:busy?) (mail/setup:drop-from-card! 'looking))
                                 found))))
                   (let ([person (%ask "Your name, as others see it: " (%last-name))])
                     (mail/setup:card-field! 'person "Your name" person)
                     (let*-values ([(receiving sending) (%choose-servers! domain (lambda () (%result lookup)))]
                                   [(receiving sending password mailbox) (%sign-in! address receiving sending)])
                       (mail/setup:card-field! 'kept "Password" "Kept in a file only you can read")
                       (mail/setup:card-field! 'size "On the server" (%size-text mailbox))
                       (let* ([folder (and (%folder-needed?) (%choose-folder! mailbox))]
                              [root (or folder (mail/accounts:folder))]
                              [two-way? (%way! (file-directory? (string-append root "/" address)))]
                              [a (mail/accounts:make address person receiving sending two-way? mailbox)])
                         (mail/accounts:add! a password (or folder (mail/accounts:folder)))
                         a))))
                 (lambda () (when (and lookup (not (eq? (task-state lookup) 'done))) (cancel-task lookup)))))))])
    (mail/setup:go-to-account! (mail/accounts:address added))
    added))

;;; Changing

(define (%now a)
  (or (find (lambda (o) (string=? (mail/accounts:address o) (mail/accounts:address a))) (mail/accounts:all))
      (error 'mail:change-account "This account has been removed")))

(define (%with-account-card a thunk)
  (mail/setup:call-with-card (mail/accounts:address a)
    (lambda ()
      (%show-servers! (mail/accounts:receiving a) (mail/accounts:sending a))
      (thunk))))

(define (change-password! a)
  (%with-account-card a
    (lambda ()
      (let-values ([(receiving sending password mailbox) (%sign-in! (mail/accounts:address a) (mail/accounts:receiving a) (mail/accounts:sending a))])
        (mail/accounts:change! (mail/accounts:with-servers (%now a) receiving sending mailbox) password)
        (ask:message "Password saved")))))

(define (%servers! a)
  (%with-account-card a
    (lambda ()
      (let*-values ([(receiving sending) (%change-servers! (mail/accounts:receiving a) (mail/accounts:sending a))]
                    [(receiving sending password mailbox) (%sign-in! (mail/accounts:address a) receiving sending)])
        (mail/accounts:change! (mail/accounts:with-servers (%now a) receiving sending mailbox) password)
        (ask:message "Servers saved")))))

(define (%split-at-commas text)
  (let loop ([chars (string->list text)] [part '()] [parts '()])
    (define (with-part) (let ([s (clean-text (list->string (reverse part)))]) (if (string=? s "") parts (cons s parts))))
    (cond
      [(null? chars) (reverse (with-part))]
      [(char=? (car chars) #\,) (loop (cdr chars) '() (with-part))]
      [else (loop (cdr chars) (cons (car chars) part) parts)])))

(define (%join texts) (if (null? texts) "" (fold-left (lambda (joined text) (string-append joined ", " text)) (car texts) (cdr texts))))

(define (%addresses! a)
  (let* ([given (%split-at-commas (%ask "Other addresses, with commas between them: " (%join (mail/accounts:other-addresses a))))]
         [read (map (lambda (text)
                      (let-values ([(address why) (mail/accounts:read-address text a)])
                        (or address (error 'mail:change-account why))))
                    given)])
    (mail/accounts:change! (mail/accounts:with-other-addresses (%now a) (remp (lambda (o) (string-ci=? o (mail/accounts:address a))) read)) #f)))

(define (change! a)
  (let ([what (ask:choice (format "Change of ~a: " (mail/accounts:address a))
                (list (vector "Your name" 'name (mail/accounts:name a))
                      (vector "Other addresses" 'addresses (%join (mail/accounts:other-addresses a)))
                      (vector "Servers" 'servers
                        (%join (list (server-host (mail/accounts:receiving a)) (server-host (mail/accounts:sending a)))))))])
    (case what
      [(name)
       (let ([name (%ask "Your name, as others see it: " (mail/accounts:name a))])
         (mail/accounts:change! (mail/accounts:with-name (%now a) name) #f))]
      [(addresses) (%addresses! a)]
      [else (%servers! a)])))

(define (%counted n one many) (format "~:d ~a" n (if (= n 1) one many)))

(define (%pending-text a)
  (ask:message "Counting what the next fetch would change on the server…")
  (let-values ([(added removed marks) (mail/accounts:pending-changes a)])
    (cond
      [(not added) "What you read, starred, archived and deleted here goes to the server at the next fetch. Make it two-way? "]
      [(= 0 added removed marks) "The next fetch changes nothing on the server. Make it two-way? "]
      [else
       (format "The next fetch changes the server: ~a added to folders, ~:d removed, ~a changed. Make it two-way? "
         (%counted added "message" "messages") removed (%counted marks "mark" "marks"))])))

(define (toggle-two-way! a)
  (let ([gone (mail/accounts:missing-folder)]) (when gone (%refuse 'mail:toggle-two-way (mail/store:not-there-text gone))))
  (when (or (mail/accounts:two-way? a) (ask:y-or-n? (%pending-text a)))
    (mail/accounts:change! (mail/accounts:with-two-way (%now a) (not (mail/accounts:two-way? a))) #f)))

(define (%in-outbox? a) (exists (lambda (item) (eq? (mail/send:item-account item) (mail/accounts:account a))) (mail/send:items)))

(define (%read-removal a)
  (let ([asked (format "Remove ~a? The server keeps its mail" (mail/accounts:address a))] [here (mail/accounts:folder-of a)])
    (if (file-directory? here)
        (ask:multiple-choice (string-append asked ". Here: ")
          (list (ask:option "k" (format "keep the ~a fetched" (mail/parts:size-text (mail/accounts:bytes-here here))) 'keep)
                (ask:option "d" "delete them" 'delete) (ask:option "q" "quit" 'quit)))
        (if (ask:y-or-n? (string-append asked ". ")) 'keep 'quit))))

(define (remove! a)
  (define who 'mail:remove-account)
  (let ([refuse-outbox (lambda () (when (%in-outbox? a) (%refuse who (format "A message from ~a is in the outbox" (mail/accounts:address a)))))])
    (refuse-outbox)
    (let ([answer (%read-removal a)])
      (unless (eq? answer 'quit)
        (refuse-outbox)
        (mail/accounts:remove! (%now a) (eq? answer 'delete))
        (when (and (pair? (tables:entries mail/store:accounts)) (not (mail/accounts:missing-folder))) (mail/store:index!))
        (ask:message (format "Removed ~a" (mail/accounts:address a)))))))

(define (move-folder!)
  (define who 'mail:move-folder)
  (when (null? (mail/accounts:in-use)) (%refuse who "There is no account whose mail to move"))
  (when (mail/accounts:users-folder?) (%refuse who "init.ss names an account, so its notmuch configuration says where mail is"))
  (let* ([from (mail/accounts:folder)] [there? (not (mail/accounts:missing-folder))]
         [to (%read-folder "Move the mail to: "
               (%folder-choices (if there? (+ mail/accounts:least-room (mail/accounts:bytes-here from)) 0) from))])
    (let ([why (%folder-problem to)]) (when why (%refuse who why)))
    (ask:message (format "Moving the mail to ~a…" (files:abbreviated-path to)))
    (mail/accounts:move! to)
    (ask:message (format "The mail is in ~a" (files:abbreviated-path to)))))
