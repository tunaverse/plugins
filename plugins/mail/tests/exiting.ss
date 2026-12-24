#!tuna
(import (tuna) (test) (test-runner) (processes) (mail-test maildir) (mail-test server))

(mail-test/maildir:require-programs! '("notmuch" "mbsync" "dovecot" "openssl"))
(mail-test/server:start! '(("alice" . "secret")))

(test "a sync still running when Tuna exits ends with it, unasked"
  (let* ([home (mail-test/maildir:home "child")] [pid-file (string-append home "/passcmd.pid")])
    (mail-test/maildir:run! "mkdir" "-p" home)
    (mail-test/server:write-mbsyncrc! (list (list "srv" "alice" (format "sh -c 'echo $$ > ~a; exec sleep 600'" pid-file)))
      (cons 'home home))
    (let-values ([(status errors) (test-runner:run-file "exit/syncing.ss" home)])
      (check-equal? 0 status)
      (check-equal? "" errors))
    (let ([pid (car (mail-test/maildir:split-lines (utf8->string (mail-test/maildir:read-file pid-file))))])
      (test-runner:wait-until
        (lambda ()
          (let-values ([(status output errors) (processes:run "kill" (list "-0" pid) #f (processes:options [separate-stderr #t]))])
            (not (eqv? status 0))))))))

(mail-test/server:stop!)
