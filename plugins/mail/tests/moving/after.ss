#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (tables) (mail store) (mail accounts) (mail sync) (mail-test maildir) (mail-test kept))

(options:set! ask:message-writer (lambda (text) (void)))
(mail-test/kept:stub-mbsync!)
(mail-test/kept:wait-until-fetched!)
(mail-test/kept:forget-runs!)

(define old mail-test/kept:old)
(define new mail-test/kept:new)

(test "a whole copy is left"
  (check (exists mail-test/kept:whole? (list old new (string-append old "/.tuna-leaving") (string-append new "/.tuna-arriving")))))

(test "nothing is fetched into a part of the mail"
  (mail/sync:run)
  (mail-test/kept:wait-until-fetched!)
  (if (mail/accounts:missing-folder)
      (check-equal? '() (mail-test/kept:ran))
      (check (for-all
               (lambda (a) (let ([folder (string-append (mail/accounts:folder-of a) "/INBOX/new")])
                             (and (file-directory? folder) (equal? (mail-test/kept:names) (list-sort string<? (directory-list folder))))))
               (mail/accounts:in-use)))))

(test "where the folder has gone, its account can be told where its mail is"
  (when (mail/accounts:missing-folder)
    (mail/accounts:move! new)
    (check (mail-test/kept:whole? new))
    (check-equal? #f (mail/accounts:missing-folder)))
  (mail-test/kept:wait-until-fetched!)
  (check (> (mail/store:count "*" #t) 0)))
