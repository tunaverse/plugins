#!tuna
(import (tuna) (test) (test-runner) (mail-test maildir) (mail-test sending))

(mail-test/maildir:require-programs! '("msmtp" "python3"))

(test "two Tunas on one data folder send each message once, and neither calls the other's sending unknown"
  (let ([home (mail-test/maildir:home "shared")] [server (mail-test/sending:start! "two" "gate" "ok")] [first #f])
    (mail-test/maildir:run! "mkdir" "-p" home)
    (mail-test/sending:write-msmtprc! (list (list "personal" "me@gmail.com" (mail-test/sending:port server))) home)
    (let ([a (spawn-task (lambda (restore) (test-runner:run-file "two/a.ss" home)))])
      (mail-test/sending:wait-until-held! server 0)
      (let-values ([(status errors) (test-runner:run-file "two/b.ss" home)])
        (check-equal? 0 status)
        (check-equal? "" errors))
      (mail-test/sending:release! server 0)
      (let-values ([(how results) (join-task a)])
        (check-equal? 'returned how)
        (check-equal? '(0 "") results)))
    (check-equal? 2 (mail-test/sending:sessions server))
    (check (mail-test/maildir:contains? (mail-test/sending:data server 0) "<t1@gmail.com>"))
    (check (mail-test/maildir:contains? (mail-test/sending:data server 1) "<t2@gmail.com>"))
    (mail-test/sending:stop! server)))
