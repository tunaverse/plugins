#!tuna
(import (tuna) (test) (test-runner) (mail-test maildir) (mail-test kept))

(mail-test/maildir:require-programs! '("notmuch"))

(define (run! file home status)
  (let-values ([(ended errors) (test-runner:run-file file home)])
    (check-equal? status ended)
    (when (eqv? status 0) (check-equal? "" errors))))

(test "the accounts, their folder and what a first fetch still has to bring come back at the next start, and the programs' files with them"
  (let ([home (mail-test/maildir:home "again")])
    (mail-test/maildir:run! "mkdir" "-p" home)
    (run! "accounts-restart/adding.ss" home 0)
    (check-equal? "" (mail-test/maildir:run! "sh" "-c" (format "grep -rl secret '~a/.local/share/tuna/saved' || true" home)))
    (mail-test/maildir:run! "rm" (string-append home "/.local/share/tuna/mail/accounts/mbsyncrc") (string-append home "/.local/share/tuna/mail/accounts/msmtprc"))
    (mail-test/maildir:write-file! (string-append home "/.local/share/tuna/mail/accounts/passwords/robin@work.example.1.2.new") "half")
    (run! "accounts-restart/after.ss" home 0)))
