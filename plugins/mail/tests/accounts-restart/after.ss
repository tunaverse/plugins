#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (tables) (mail store) (mail servers) (mail accounts) (mail sync) (mail-test maildir) (mail-test kept))

(options:set! ask:message-writer (lambda (text) (void)))

(test "both accounts are there before anything has run, and mail is read from their folder"
  (check-equal? mail-test/kept:addresses (map car (tables:entries mail/store:accounts)))
  (check-equal? mail-test/kept:old (mail/accounts:folder))
  (check-equal? 40 (mail/store:count "*" #t)))

(test "each is as it was"
  (let ([a (car (mail/accounts:all))])
    (check-equal? '("robin@work.example" "Robin" #t #f)
      (list (mail/accounts:address a) (mail/accounts:name a) (mail/accounts:two-way? a) (mail/accounts:expected a)))
    (check-equal? '("imap.home.example" 993 tls "robin@work.example")
      (let ([s (mail/accounts:receiving a)]) (list (server-host s) (server-port s) (server-security s) (server-login s (mail/accounts:address a)))))
    (check-equal? "Sent" (mail/store:account-folder (mail/accounts:account a) (mail/store:role sent)))))

(test "the programs' files are written again, and what a crash left of a password goes"
  (mail-test/kept:stub-mbsync!)
  (mail/accounts:prepared!)
  (check-equal? '("mbsyncrc" "msmtprc" "notmuch-config" "passwords") (list-sort string<? (directory-list mail/accounts:settings-folder)))
  (check-equal? (list-sort string<? mail-test/kept:addresses) (list-sort string<? (directory-list (string-append mail/accounts:settings-folder "/passwords")))))
