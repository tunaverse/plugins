#!tuna
(import (tuna) (test) (test-runner) (mail-test maildir) (mail-test sending))

(mail-test/maildir:require-programs! '("msmtp" "python3" "notmuch"))

(test "a message being sent when Tuna died is never sent again by itself; one queued goes out at the next start"
  (let ([home (mail-test/maildir:home "child")] [server (mail-test/sending:start! "restart" "hold" "ok")])
    (mail-test/maildir:run! "mkdir" "-p" home)
    (mail-test/sending:write-msmtprc!
      (list (list "personal" "me@gmail.com" (mail-test/sending:port server)) (list "work" "work@gmail.com" 1))
      home)
    (let-values ([(status errors) (test-runner:run-file "restart/killed.ss" home)])
      (check-equal? 137 status))
    (let-values ([(status errors) (test-runner:run-file "restart/after.ss" home)])
      (check-equal? 0 status)
      (check-equal? "" errors))
    (check-equal? 2 (mail-test/sending:sessions server))
    (check (mail-test/maildir:contains? (mail-test/sending:data server 0) "Message-ID: <d1@gmail.com>"))
    (check (mail-test/maildir:contains? (mail-test/sending:data server 1) "Message-ID: <d2@gmail.com>"))
    (mail-test/sending:stop! server)))

(test "a message sent whose copy was being filed when Tuna died is kept as sent, and retry files its copy; a crash's leftovers go"
  (let ([home (mail-test/maildir:home "copying")] [server (mail-test/sending:start! "copying" "ok")])
    (mail-test/maildir:run! "mkdir" "-p" home)
    (mail-test/sending:write-msmtprc! (list (list "purelymail" "jay@example.org" (mail-test/sending:port server))) home)
    (let-values ([(status errors) (test-runner:run-file "restart/copying.ss" home)])
      (check-equal? 137 status))
    (let ([outbox (string-append home "/.local/share/tuna/mail/outbox/")])
      (for-each (lambda (name) (mail-test/maildir:write-file! (string-append outbox name) "left"))
                '("1796000000.000000001.1.0.eml" "1796000000.000000002.1.0.ss.1.2.new")))
    (let-values ([(status errors) (test-runner:run-file "restart/copied.ss" home)])
      (check-equal? 0 status)
      (check-equal? "" errors))
    (check-equal? 1 (mail-test/sending:sessions server))
    (mail-test/sending:stop! server)))
