#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (options) (buffers) (echo-area) (tables) (processes)
        (mail) (mail servers) (mail store) (mail sign-in) (mail accounts) (mail setup) (mail sync) (mail send)
        (mail-test maildir) (mail-test server) (mail-test sending) (mail-test signing) (mail-test screens) (mail-test adding))

(mail-test/maildir:require-programs! '("notmuch" "mbsync" "msmtp" "dovecot" "openssl" "python3"))
(mail-test/server:require-sessions!)
(mail-test/adding:start!)

(define robin mail-test/adding:robin)
(define password "s3cretword")

(define (add! receiving sending)
  (when (mail-test/adding:added robin) (mail/accounts:remove! (mail-test/adding:added robin) #f))
  (mail/accounts:add!
    (mail/accounts:make robin "Robin" receiving sending #f (mail/sign-in:make-mailbox '((sent . "Sent")) #f 3 #f)) password (mail-test/maildir:mail-root))
  (mail-test/adding:wait-until-idle!))

(define (holding-password)
  (append
    (map buffers:name
         (filter (lambda (b) (mail/sign-in:holds-secret? (mail-test/screens:text-of b) (mail/sign-in:secrets password (list robin)))) (buffers:all)))
    (mail-test/maildir:split-lines
      (mail-test/maildir:run! "sh" "-c" "grep -rlE 's3cretword|czNjcmV0d29yZA' \"$1\" | grep -v '/passwords/' || true" "sh" (mail-test/maildir:home ".local/share/tuna")))))

(test "a server that repeats the password in refusing a fetch puts it in no buffer, no log, no message and no file"
  (mail:accounts)
  (for-each
    (lambda (mode)
      (let ([server (mail-test/signing:start-imap! mode)])
        (add! (mail-test/signing:receiving (mail-test/signing:port server)) (mail-test/adding:sending))
        (check-equal? "robin@work.example: imap.localhost refused the password" (mail/sync:result-message (mail/sync:last-result)))
        (check-equal? "Mail sync failed: robin@work.example: imap.localhost refused the password" (echo-area:current-message))
        (mail-test/adding:wait-until-shows! "imap.localhost refused the password at ")
        (check (mail-test/maildir:contains? (mail-test/screens:text-of (buffers:find "*mail-sync*")) "returned an error: "))
        (check-equal? '() (holding-password))
        (mail-test/signing:stop-imap! server)))
    '("echo" "echo64")))

(test "nor does one that repeats it in refusing a message"
  (let ([server (mail-test/sending:start-tls! "echoing" "authecho")])
    (add! (mail-test/adding:receiving) (mail-test/adding:sending server))
    (mail-test/maildir:make-folder! (string-append robin "/Sent"))
    (let ([item (mail/send:submit (tables:ref mail/store:accounts robin) (mail-test/sending:message "out@x" robin "ann@example.net"))])
      (check-equal? 'failed (mail-test/sending:outcome item))
      (check-equal? "msmtp failed, and what the server said held the password" (mail/send:item-error item))
      (check-equal? '() (holding-password)))
    (mail-test/sending:stop! server)))

(mail-test/adding:stop!)
