#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (tables) (options) (buffers) (views) (minibuffer)
        (mail) (mail store) (mail accounts) (mail setup) (mail sync) (mail send)
        (mail-test maildir) (mail-test server) (mail-test sending) (mail-test signing) (mail-test screens) (mail-test adding))

(mail-test/maildir:require-programs! '("notmuch" "mbsync" "msmtp" "curl" "dovecot" "openssl" "python3"))
(mail-test/server:require-sessions!)
(mail-test/adding:start!)

(define robin mail-test/adding:robin)
(define dee mail-test/adding:dee)

(mail-test/server:deliver! robin (mail-test/adding:letter "one@x" robin))
(mail-test/server:deliver! dee (mail-test/adding:letter "dee@x" dee))

(mail-test/maildir:write-file! (mail-test/maildir:home "mbsync-password") mail-test/signing:password)
(mail-test/server:write-mbsyncrc! (list (list "work" robin (format "cat ~a" (mail-test/maildir:home "mbsync-password")))))
(mail-test/sending:write-msmtprc! (list (list "work" robin (mail-test/sending:port (mail-test/adding:smtp)))))
(mail-test/maildir:write-file! (mail-test/maildir:home ".notmuch-config")
  (format "[database]\npath=~a\n[user]\nname=Robin Vale\nprimary_email=~a\n[new]\ntags=unread;new-here;\nignore=.mbsyncstate;\n[maildir]\nsynchronize_flags=true\n" (mail-test/maildir:mail-root) robin))

(define (write-in-init!) (tables:set! mail/store:accounts "work" (mail/store:account [maildir "work"] [addresses robin])))

(write-in-init!)

(define users-files '(".mbsyncrc" ".msmtprc" ".notmuch-config"))

(define (users-texts) (map (lambda (name) (mail-test/adding:text-of (mail-test/maildir:home name))) users-files))

(define before (users-texts))

(define (commands)
  (filter (lambda (line) (mail-test/maildir:starts-with? line "mbsync -"))
          (mail-test/maildir:split-lines (mail-test/screens:text-of (buffers:find "*mail-sync*")))))

(define (sync!)
  (mail/sync:run)
  (test-runner:wait-until (lambda () (not (mail/sync:running?))))
  (check-equal? #f (mail/sync:result-message (mail/sync:last-result))))

(test "with no account added here the user's program and files alone are used"
  (sync!)
  (check-equal? '("mbsync -V --all") (commands))
  (check-equal? #f (file-exists? mail/accounts:settings-folder))
  (check-equal? 1 (mail/store:count "tag:new-here")))

(test "an account added beside one of init.ss goes into the same mail folder, which is not asked for"
  (mail-test/adding:to-password! dee "Dee")
  (mail-test/adding:answer! "Password: " "secret")
  (mail-test/adding:press! "How? " "r")
  (mail-test/adding:wait-until-idle!)
  (check (mail/accounts:users-folder?))
  (check-equal? (string-append (mail-test/maildir:mail-root) "/" dee) (mail/accounts:folder-of (mail-test/adding:added dee)))
  (check-equal? 2 (mail/store:count "folder:/INBOX/")))

(test "the user's program fetches first, then Tuna's, each its own accounts, and one run brings both"
  (mail-test/server:deliver! robin (mail-test/adding:letter "two@x" robin))
  (mail-test/server:deliver! dee (mail-test/adding:letter "dee2@x" dee))
  (sync!)
  (check-equal?
    (list "mbsync -V --all" (format "mbsync -V -c ~a inbox-~a" mail/accounts:mbsync-file dee) (format "mbsync -V -c ~a folders-~a" mail/accounts:mbsync-file dee))
    (commands))
  (check-equal? 4 (mail/store:count "folder:/INBOX/")))

(test "Tuna's notmuch file is the user's with the address put in, and no file of the user's has changed"
  (let ([text (mail-test/adding:text-of (mail-test/adding:settings "notmuch-config"))])
    (check (mail-test/maildir:contains? text "new-here"))
    (check (mail-test/maildir:contains? text (string-append "other_email=" dee)))
    (check (mail-test/maildir:contains? text ".mbsyncstate.lock")))
  (check-equal? before (users-texts))
  (check-equal? 4 (mail/store:count "tag:new-here")))

(test "the account of init.ss comes first, so it writes a new message, and each sends with its own settings"
  (check-equal? (list "work" dee) (map car (tables:entries mail/store:accounts)))
  (let ([n (mail-test/sending:sessions (mail-test/adding:smtp))])
    (check-equal? 'accepted
      (mail-test/sending:outcome (mail/send:submit (tables:ref mail/store:accounts dee) (mail-test/sending:message "out@x" dee "ann@example.net"))))
    (check-equal? (format "AUTH ~a secret" dee) (car (mail-test/sending:envelope (mail-test/adding:smtp) n)))))

(test "the mail folder is not moved here, where init.ss's account has its mail"
  (mail:accounts)
  (mail-test/screens:wait-until (lambda () (not (mail-test/adding:shows? "Move the mail folder…"))))
  (check-equal? "init.ss names an account, so its notmuch configuration says where mail is" (mail-test/screens:refused-by "f")))

(test "with the mail folder gone the user's program does not run either"
  (let ([away (mail-test/maildir:home "away")])
    (rename-file (mail-test/maildir:mail-root) away)
    (mail/sync:run)
    (test-runner:wait-until (lambda () (not (mail/sync:running?))))
    (check-equal? "The mail folder ~/Mail is not there. Is its drive connected?" (mail/sync:result-message (mail/sync:last-result)))
    (check-equal? #f (mail-test/maildir:contains? (mail-test/screens:text-of (buffers:find "*mail-sync*")) "exited"))
    (check-equal? #f (file-exists? (mail-test/maildir:mail-root)))
    (rename-file away (mail-test/maildir:mail-root))
    (sync!)))

(test "an address init.ss has too is init.ss's, and the row says so; taken out there, the one added here is used again"
  (tables:set! mail/store:accounts "home" (mail/store:account [maildir "home"] [addresses (string-append "D" (substring dee 1 (string-length dee)))]))
  (mail/accounts:prepare!)
  (check-equal? '() (mail/accounts:in-use))
  (check-equal? #f (tables:ref mail/store:accounts dee))
  (test-user:press! "g")
  (mail-test/adding:wait-until-shows! "The one added here with its address is not used")
  (check-equal? #f (file-exists? mail/accounts:mbsync-file))
  (check (file-exists? (mail-test/adding:settings "passwords" dee)))
  (tables:remove! mail/store:accounts "home")
  (mail/accounts:prepare!)
  (check-equal? (list dee) (map mail/accounts:address (mail/accounts:in-use)))
  (check (tables:ref mail/store:accounts dee)))

(mail-test/adding:stop!)
