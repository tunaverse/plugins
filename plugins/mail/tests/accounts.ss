#!tuna
(import (tuna) (test) (test-runner) (tables) (options) (plugins) (processes) (mail store) (mail-test maildir))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)

(define (syntax-message form)
  (guard (c [(syntax-violation? c) (list (and (who-condition? c) (condition-who c)) (condition-message c))])
    (eval form (interaction-environment))
    'no-violation))

(define (raised-message thunk)
  (guard (c [(message-condition? c) (condition-message c)]) (thunk) 'no-raise))

(define (warnings thunk count)
  (map (lambda (c) (apply format #f (condition-message c) (condition-irritants c)))
       (test-runner:reports-during thunk count)))

(define (stub! name script)
  (let ([path (mail-test/maildir:home "bin" name)])
    (mail-test/maildir:write-file! path (string-append "#!/bin/sh\n" script))
    (mail-test/maildir:run! "chmod" "+x" path)
    path))

(test "an account needs its maildir and addresses clauses; unknown, repeated and misplaced clauses are syntax errors"
  (check-equal? '(mail/store:account "missing clause maildir") (syntax-message '(mail/store:account [addresses "a@x.org"])))
  (check-equal? '(mail/store:account "missing clause addresses") (syntax-message '(mail/store:account [maildir "x"])))
  (check-equal? '(mail/store:account "unknown clause") (syntax-message '(mail/store:account [maildir "x"] [addresses "a@x.org"] [colour "red"])))
  (check-equal? '(mail/store:account "clause given twice") (syntax-message '(mail/store:account [maildir "x"] [maildir "y"] [addresses "a@x.org"])))
  (check-equal? '(mail/store:account "not a role")
    (syntax-message '(mail/store:account [maildir "x"] [addresses "a@x.org"] [folders [outbox "Out"]])))
  (check-equal? '(mail/store:account "server is only for sent")
    (syntax-message '(mail/store:account [maildir "x"] [addresses "a@x.org"] [folders [trash server]])))
  (check-equal? '(mail/store:account "remove is only for archive")
    (syntax-message '(mail/store:account [maildir "x"] [addresses "a@x.org"] [folders [inbox remove]])))
  (check-equal? '(mail/store:account "role given twice")
    (syntax-message '(mail/store:account [maildir "x"] [addresses "a@x.org"] [folders [spam "A"] [spam "B"]])))
  (check-equal? '(mail/store:account "expected [preset gmail] or [preset plain]")
    (syntax-message '(mail/store:account [maildir "x"] [addresses "a@x.org"] [preset outlook])))
  (check (pair? (syntax-message '(mail/store:role outbox)))))

(test "an account's addresses must be addresses, and one at least"
  (check-equal? "not an address: nobody" (raised-message (lambda () (mail/store:account [maildir "x"] [addresses "nobody"]))))
  (check-equal? "an account needs an address" (raised-message (lambda () (mail/store:account [maildir "x"] [addresses])))))

(test "an account gives each role a folder by its preset, and folders override one role at a time"
  (let ([gmail (tables:ref mail/store:accounts "personal-gmail")] [plain (tables:ref mail/store:accounts "purelymail")]
        [junk (mail/store:account [maildir "work/"] [addresses "w@example.org"] [folders [spam "Spam"] [sent server]])])
    (check-equal? '("INBOX" server "[Gmail]/Drafts" "[Gmail]/Trash" "[Gmail]/Spam" remove)
      (map (lambda (r) (mail/store:account-folder gmail r)) '(inbox sent drafts trash spam archive)))
    (check-equal? '("INBOX" "Sent" "Drafts" "Trash" "Junk" "Archive")
      (map (lambda (r) (mail/store:account-folder plain r)) '(inbox sent drafts trash spam archive)))
    (check-equal? '("Spam" server "Archive") (map (lambda (r) (mail/store:account-folder junk r)) '(spam sent archive)))
    (check-equal? "work" (mail/store:account-maildir junk))
    (check-equal? '("jay@example.org" "hello@example.org") (mail/store:account-addresses plain))
    (check-equal? "Jay B" (mail/store:account-from-name gmail))
    (check-equal? #f (mail/store:account-from-name plain))))

(test "an account's signature is its text, or none"
  (check-equal? "Jay\nLisbon" (mail/store:account-signature (mail/store:account [maildir "x"] [addresses "a@x.org"] [signature "Jay\nLisbon"])))
  (check-equal? #f (mail/store:account-signature (mail/store:account [maildir "x"] [addresses "a@x.org"])))
  (check-equal? "not a signature or #f" (raised-message (lambda () (mail/store:account [maildir "x"] [addresses "a@x.org"] [signature 'jay]))))
  (check-equal? '(mail/store:account "clause given twice")
    (syntax-message '(mail/store:account [maildir "x"] [addresses "a@x.org"] [signature "a"] [signature "b"])))
  (check-equal? '(mail/store:account "expected [signature text]")
    (syntax-message '(mail/store:account [maildir "x"] [addresses "a@x.org"] [signature]))))

(test "once the configuration has loaded, an address notmuch does not know as the user's is warned about"
  (mail-test/maildir:notmuch-config! (cons 'other-email "me@gmail.com"))
  (check-equal?
    '("notmuch does not know hello@example.org as yours, so a reply to mail sent there is not from it; add it to user.other_email in ~/.notmuch-config")
    (warnings plugins:configuration-loaded 1))
  (mail-test/maildir:notmuch-config!))

(test "a shared address, a missing maildir and flags kept off the server are each warned about once"
  (tables:set! mail/store:accounts "work" (mail/store:account [maildir "work"] [addresses "jay@example.org"]))
  (mail-test/maildir:notmuch-config! (cons 'synchronize-flags "false"))
  (check-equal?
    (list "purelymail and work both have jay@example.org; leave it in one of them"
          "notmuch's maildir.synchronize_flags is false, so read marks and stars never reach the server; set it to true in ~/.notmuch-config"
          "work: the folder ~/Mail/work is missing. Make it: mkdir -p ~/Mail/work")
    (warnings plugins:configuration-loaded 3))
  (tables:remove! mail/store:accounts "work")
  (mail-test/maildir:notmuch-config!)
  (check-equal? '() (warnings (lambda () (plugins:configuration-loaded) (test-runner:wait-for-batch)) 0)))

(test "with no account, loading the configuration runs no notmuch and says nothing"
  (let ([marker (mail-test/maildir:home "ran")])
    (options:set! mail/store:notmuch-program (stub! "notmuch-marker" (format "touch ~a\nexec notmuch \"$@\"\n" marker)))
    (tables:remove! mail/store:accounts "personal-gmail")
    (tables:remove! mail/store:accounts "purelymail")
    (check-equal? '() (warnings (lambda () (plugins:configuration-loaded) (test-runner:wait-for-batch)) 0))
    (check-equal? #f (file-exists? marker))
    (options:unset! mail/store:notmuch-program)
    (mail-test/maildir:use-accounts!)))

(test "a role's query names its folder in each account, the trash and spam with their subfolders"
  (check-equal? "folder:\"personal-gmail/INBOX\" or folder:\"purelymail/INBOX\"" (mail/store:role-query (mail/store:role inbox)))
  (check-equal? "path:\"personal-gmail/[Gmail]/Trash/**\" or path:\"purelymail/Trash/**\"" (mail/store:role-query (mail/store:role trash)))
  (check-equal?
    (string-append "(path:\"personal-gmail/**\" and (from:me@gmail.com) and not folder:\"personal-gmail/[Gmail]/Drafts\""
                   " and not path:\"personal-gmail/[Gmail]/Trash/**\" and not path:\"personal-gmail/[Gmail]/Spam/**\")"
                   " or folder:\"purelymail/Sent\"")
    (mail/store:role-query (mail/store:role sent)))
  (check-equal?
    (string-append "(path:\"personal-gmail/**\" and not folder:\"personal-gmail/INBOX\" and not folder:\"personal-gmail/[Gmail]/Drafts\""
                   " and not path:\"personal-gmail/[Gmail]/Trash/**\" and not path:\"personal-gmail/[Gmail]/Spam/**\")"
                   " or folder:\"purelymail/Archive\"")
    (mail/store:role-query (mail/store:role archive)))
  (check-equal? '("Plans" "Lunch?") (map mail/store:thread-subject (mail/store:search (mail/store:role-query (mail/store:role sent)) 100 #f))))

(test "a role's query with no account defined raises"
  (tables:remove! mail/store:accounts "personal-gmail")
  (tables:remove! mail/store:accounts "purelymail")
  (check-equal? "No mail account is defined; add one to mail/store:accounts"
    (raised-message (lambda () (mail/store:role-query (mail/store:role inbox)))))
  (mail-test/maildir:use-accounts!))

(test "an account is found by an address, without case, or by a message's first file"
  (let ([plain (tables:ref mail/store:accounts "purelymail")])
    (check (eq? plain (mail/store:account-for-address "JAY@example.org")))
    (check-equal? #f (mail/store:account-for-address "nobody@example.org"))
    (check (eq? plain (mail/store:message-account (car (mail-test/maildir:messages-with "m3@example.se")))))))

(test "no procedure of mail writes mbsync's, msmtp's or notmuch's configuration"
  (let ([before (mail-test/maildir:read-file (mail-test/maildir:home ".notmuch-config"))])
    (mail/store:search "*" 100 #f)
    (mail/store:tag! '("m1@example.org") '("+seen-by-test"))
    (mail/store:index!)
    (check-equal? before (mail-test/maildir:read-file (mail-test/maildir:home ".notmuch-config")))
    (check-equal? #f (file-exists? (mail-test/maildir:home ".mbsyncrc")))
    (check-equal? #f (file-exists? (mail-test/maildir:home ".msmtprc")))))

(test "a notmuch built without sexp queries is warned about when the configuration loads, and every reading procedure refuses"
  (options:set! mail/store:notmuch-program
    (stub! "notmuch-plain"
      "if [ \"$1 $2\" = \"config list\" ]; then notmuch config list | sed 's/sexp_queries=true/sexp_queries=false/'; else exec notmuch \"$@\"; fi\n"))
  (let ([refusal "notmuch was built without sexp queries (notmuch config get built_with.sexp_queries), which mail needs"])
    (check-equal? (list refusal) (warnings plugins:configuration-loaded 1))
    (check-equal? refusal (raised-message (lambda () (mail/store:search "*" 100 #f))))
    (check-equal? refusal (raised-message (lambda () (mail/store:count "*"))))
    (check-equal? refusal (raised-message (lambda () (mail/store:tags)))))
  (options:unset! mail/store:notmuch-program)
  (check-equal? '() (warnings (lambda () (plugins:configuration-loaded) (test-runner:wait-for-batch)) 0)))
