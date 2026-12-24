#!tuna
(import (tuna) (test) (test-runner) (tables) (options) (plugins) (mail store) (mail send) (mail-test maildir) (mail-test sending))

(mail-test/maildir:require-programs! '("msmtp" "python3" "openssl"))
(mail-test/maildir:hear!)

(tables:set! mail/store:accounts "personal-gmail"
  (mail/store:account [maildir "personal-gmail"] [addresses "me@gmail.com"] [preset gmail]))

(define gmail (tables:ref mail/store:accounts "personal-gmail"))

(options:set! mail/send:timeout 2)

(define (outbox-file item extension)
  (string-append (plugins:data-folder) "/mail/outbox/" (mail/send:item-id item) extension))

(define (send-to server lines bytes)
  (mail-test/sending:write-msmtprc! (list (cons* "gmail" "me@gmail.com" (mail-test/sending:port server) lines)))
  (let ([item (mail/send:submit gmail bytes)])
    (mail-test/sending:outcome item)
    (let ([said (mail-test/maildir:said)])
      (mail-test/maildir:forget-said!)
      (values item said))))

(define (small id) (mail-test/sending:message id "me@gmail.com" "bob@example.org"))

(define (check-ends item said state reason)
  (check-equal? state (mail/send:item-state item))
  (check-equal? reason (mail/send:item-error item))
  (check-equal?
    (list "Sending mail…"
          (if (eq? state 'failed)
              (string-append "Could not send mail: " reason)
              (string-append "Not known whether the mail went out: " reason)))
    said)
  (check-equal? (list item) (mail/send:items state)))

(define (check-cancels item)
  (mail/send:cancel item)
  (check-equal? '() (mail/send:items))
  (check-equal? #f (file-exists? (outbox-file item ".eml")))
  (check-equal? #f (file-exists? (outbox-file item ".ss"))))

(define (silent-at mode id)
  (let ([server (mail-test/sending:start! mode mode)])
    (let-values ([(item said) (send-to server '() (small id))])
      (check-ends item said 'unknown "network read error: the operation timed out")
      (let ([envelope (mail-test/sending:envelope server 0)])
        (check-cancels item)
        (mail-test/sending:stop! server)
        envelope))))

(test "mail/send:timeout reaches msmtp, and wins over msmtprc's timeout"
  (check-equal? 600 (begin (options:unset! mail/send:timeout) (mail/send:timeout)))
  (options:set! mail/send:timeout 2)
  (let ([server (mail-test/sending:start! "override" "silentgreeting")])
    (let-values ([(item said) (send-to server '("timeout 3600") (small "t0@gmail.com"))])
      (check-ends item said 'unknown "network read error: the operation timed out")
      (check-cancels item))
    (mail-test/sending:stop! server)))

(test "no greeting: unknown, since msmtp's line is the same at every read"
  (check-equal? '() (silent-at "silentgreeting" "t1@gmail.com")))

(test "no answer to EHLO: unknown"
  (check-equal? '() (silent-at "silentehlo" "t7@gmail.com")))

(test "no answer to MAIL: unknown"
  (check-equal? '("MAIL FROM:<me@gmail.com>") (silent-at "silentmail" "t2@gmail.com")))

(test "no answer to RCPT: unknown"
  (check-equal? '("MAIL FROM:<me@gmail.com>" "RCPT TO:<bob@example.org>") (silent-at "silentrcpt" "t8@gmail.com")))

(test "no answer to DATA: unknown"
  (check-equal? '("MAIL FROM:<me@gmail.com>" "RCPT TO:<bob@example.org>") (silent-at "silentdata" "t3@gmail.com")))

(test "no answer after the message's end: unknown"
  (let ([server (mail-test/sending:start! "silentend" "hold")])
    (let-values ([(item said) (send-to server '() (small "t4@gmail.com"))])
      (check-ends item said 'unknown "network read error: the operation timed out")
      (check (mail-test/maildir:contains? (mail-test/sending:data server 0) "Message-ID: <t4@gmail.com>"))
      (check-cancels item))
    (mail-test/sending:stop! server)))

(test "no answer after the server took the message: accepted"
  (let ([server (mail-test/sending:start! "silentquit" "silentquit")])
    (let-values ([(item said) (send-to server '() (small "t9@gmail.com"))])
      (check-equal? 'accepted (mail/send:item-state item))
      (check-equal? '("Sending mail…" "Mail sent") said)
      (check-equal? '() (mail/send:items)))
    (mail-test/sending:stop! server)))

(test "a server that stops reading the message: failed, since its end was never written"
  (let ([server (mail-test/sending:start! "stopreading" "stopreading")])
    (let-values ([(item said) (send-to server '() (mail-test/sending:large-message "t5@gmail.com" "me@gmail.com" "bob@example.org"))])
      (check (member (mail/send:item-error item) '("network write error" "network write error: the operation timed out")))
      (check-ends item said 'failed (mail/send:item-error item))
      (check-cancels item))
    (mail-test/sending:stop! server)))

(test "a TLS server gone silent, which msmtp waits on for ever: stopped after three timeouts, unknown"
  (let ([server (mail-test/sending:start-tls! "tls-silent" "silentgreeting")])
    (let-values ([(item said)
                  (send-to server
                    (list "tls on" "tls_starttls off" (string-append "tls_trust_file " (mail-test/sending:certificate)))
                    (small "t6@gmail.com"))])
      (check-ends item said 'unknown "msmtp did not finish within 6 seconds")
      (check-equal? 1 (mail-test/sending:sessions server))
      (check-cancels item))
    (mail-test/sending:stop! server)))
