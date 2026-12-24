#!tuna
(import (tuna) (test) (test-runner) (tables) (options) (processes) (mail store) (mail send) (mail-test maildir) (mail-test sending))

(mail-test/maildir:require-programs! '("msmtp" "python3" "openssl"))
(mail-test/maildir:hear!)

(tables:set! mail/store:accounts "personal-gmail"
  (mail/store:account [maildir "personal-gmail"] [addresses "me@gmail.com"] [preset gmail]))

(define gmail (tables:ref mail/store:accounts "personal-gmail"))

(define %count 0)

(define (next-id)
  (set! %count (fx+ %count 1))
  (format "o~a@gmail.com" %count))

(define (send-through mode . lines)
  (let ([server (mail-test/sending:start! mode mode)])
    (mail-test/sending:write-msmtprc! (list (cons* "gmail" "me@gmail.com" (mail-test/sending:port server) lines)))
    (let ([item (mail/send:submit gmail (mail-test/sending:message (next-id) "me@gmail.com" "bob@example.org"))])
      (mail-test/sending:outcome item)
      (let ([said (mail-test/maildir:said)])
        (mail-test/maildir:forget-said!)
        (mail-test/sending:stop! server)
        (values item said)))))

(define (send-over-tls mode . lines)
  (let ([server (mail-test/sending:start-tls! (string-append "tls-" mode) mode)])
    (mail-test/sending:write-msmtprc!
      (list (cons* "gmail" "me@gmail.com" (mail-test/sending:port server) "tls on" "tls_starttls off" lines)))
    (let ([item (mail/send:submit gmail (mail-test/sending:message (next-id) "me@gmail.com" "bob@example.org"))])
      (mail-test/sending:outcome item)
      (let ([said (mail-test/maildir:said)])
        (mail-test/maildir:forget-said!)
        (values item said server)))))

(define (refused-port . lines)
  (mail-test/sending:write-msmtprc! (list (cons* "gmail" "me@gmail.com" 1 lines)))
  (let ([item (mail/send:submit gmail (mail-test/sending:message (next-id) "me@gmail.com" "bob@example.org"))])
    (mail-test/sending:outcome item)
    (let ([said (mail-test/maildir:said)])
      (mail-test/maildir:forget-said!)
      (values item said))))

(define (check-ends item said state reason)
  (check-equal? state (mail/send:item-state item))
  (check-equal? reason (mail/send:item-error item))
  (check-equal?
    (list "Sending mail…"
          (if (eq? state 'failed)
              (string-append "Could not send mail: " reason)
              (string-append "Not known whether the mail went out: " reason)))
    said)
  (check (memq item (mail/send:items state))))

(test "a server that takes the message: accepted, said, and gone from the outbox"
  (let-values ([(item said) (send-through "ok")])
    (check-equal? 'accepted (mail/send:item-state item))
    (check-equal? #f (mail/send:item-error item))
    (check-equal? '("Sending mail…" "Mail sent") said)
    (check-equal? '() (mail/send:items))))

(test "no server listening: failed, with msmtp's reason"
  (let-values ([(item said) (refused-port)])
    (check-ends item said 'failed "cannot connect to 127.0.0.1, port 1: Connection refused")))

(test "a greeting refused: failed, with the server's answer"
  (let-values ([(item said) (send-through "greet554")])
    (check-ends item said 'failed "cannot get initial OK message from server: 554 no service here")))

(test "a password refused: failed"
  (let-values ([(item said) (send-through "auth535" "auth plain" "user me" "passwordeval printf wrong")])
    (check-ends item said 'failed "authentication failed (method PLAIN): 535 5.7.8 authentication credentials invalid")))

(test "the sender refused: failed"
  (let-values ([(item said) (send-through "mailfrom550")])
    (check-ends item said 'failed
      "envelope from address me@gmail.com not accepted by the server: 550 5.7.1 sender refused")))

(test "a recipient refused: failed, naming the recipient"
  (let-values ([(item said) (send-through "rcpt550")])
    (check-ends item said 'failed
      "recipient address bob@example.org not accepted by the server: 550 5.1.1 no such user")))

(test "the message's data refused before it was sent: failed"
  (let-values ([(item said) (send-through "data554")])
    (check-ends item said 'failed "the server does not accept mail data: 554 5.3.0 no data accepted")))

(test "the message refused at its end, for now or for good: failed"
  (let-values ([(item said) (send-through "451afterdata")])
    (check-ends item said 'failed "the server did not accept the mail: 451 4.3.0 queue failure"))
  (let-values ([(item said) (send-through "554afterdata")])
    (check-ends item said 'failed "the server did not accept the mail: 554 5.6.0 rejected content")))

(test "a server's words are said without what would hide or turn them"
  (let-values ([(item said) (send-through "554odd")])
    (check-ends item said 'failed "the server did not accept the mail: 554 5.6.0 no knaht you")))

(test "the connection dropped after the message's end: unknown"
  (let-values ([(item said) (send-through "dropafterdata")])
    (check-ends item said 'unknown "the server sent an empty reply")))

(test "TLS refused before anything is sent: failed"
  (let-values ([(item said) (send-through "ok" "tls on" "tls_starttls off")])
    (check (mail-test/maildir:contains? (mail/send:item-error item) "TLS handshake failed"))
    (check-equal? 'failed (mail/send:item-state item)))
  (let-values ([(item said) (send-through "ok" "tls on" "tls_starttls on")])
    (check-ends item said 'failed "the server does not support TLS via the STARTTLS command")))

(test "msmtp stopped before it connected: failed, with its line"
  (mail-test/sending:write-msmtprc! (list (list "gmail" "me@gmail.com" 1 "auth plain" "user me" "password secret")))
  (mail-test/maildir:run! "chmod" "644" (mail-test/maildir:home ".msmtprc"))
  (let ([item (mail/send:submit gmail (mail-test/sending:message (next-id) "me@gmail.com" "bob@example.org"))])
    (check-equal? 'failed (mail-test/sending:outcome item))
    (check-equal? (format "~a: contains secrets and therefore must have no more than user read/write permissions"
                    (mail-test/maildir:home ".msmtprc"))
                  (mail/send:item-error item)))
  (mail-test/maildir:forget-said!)
  (let-values ([(item said) (refused-port "auth plain" "user me" "passwordeval sh -c 'echo no item found >&2; exit 1'")])
    (check-ends item said 'failed "no item found")))

(test "a password from passwordeval reaches the server, never the command line"
  (let ([server (mail-test/sending:start! "auth" "authok")])
    (mail-test/sending:write-msmtprc!
      (list (list "gmail" "me@gmail.com" (mail-test/sending:port server) "auth plain" "user me" "passwordeval printf s3cret")))
    (let ([item (mail/send:submit gmail (mail-test/sending:message (next-id) "me@gmail.com" "bob@example.org"))])
      (check-equal? 'accepted (mail-test/sending:outcome item))
      (check-equal? "AUTH me s3cret" (car (mail-test/sending:envelope server 0))))
    (mail-test/sending:stop! server))
  (mail-test/maildir:forget-said!))

(test "msmtp ended by a signal: unknown"
  (let ([server (mail-test/sending:start! "killed" "hold")])
    (mail-test/sending:write-msmtprc! (list (list "gmail" "me@gmail.com" (mail-test/sending:port server))))
    (let ([item (mail/send:submit gmail (mail-test/sending:message (next-id) "me@gmail.com" "bob@example.org"))])
      (mail-test/sending:wait-until-held! server 0)
      (let ([process (find (lambda (p) (member "msmtp" (processes:command-line p))) (processes:all))])
        (check (processes:query-on-exit? process))
        (processes:signal! process (processes:signal kill)))
      (check-equal? 'unknown (mail-test/sending:outcome item))
      (check-equal? "msmtp ended by signal 9" (mail/send:item-error item)))
    (mail-test/sending:stop! server))
  (mail-test/maildir:forget-said!))

(test "a sending program that is not installed: failed"
  (options:set! mail/send:program '("no-such-msmtp"))
  (let-values ([(item said) (refused-port)])
    (check-equal? 'failed (mail/send:item-state item))
    (check-equal? "could not start no-such-msmtp" (mail/send:item-error item))
    (check-equal? '("Could not send mail: could not start no-such-msmtp") said))
  (options:unset! mail/send:program))

(test "authentication the server does not offer, or a certificate not trusted: failed, since nothing was sent"
  (let-values ([(item said) (send-through "ok" "auth plain" "user me" "passwordeval printf secret")])
    (check-ends item said 'failed "the server does not support authentication"))
  (let-values ([(item said server) (send-over-tls "ok")])
    (check-equal? 'failed (mail/send:item-state item))
    (check (mail-test/maildir:contains? (mail/send:item-error item) "TLS certificate"))
    (mail-test/sending:stop! server)))

(test "the page's example sends over TLS, its password read by the keyring tool passwordeval names"
  (let ([tool (mail-test/maildir:home "bin" "secret-tool")])
    (mail-test/maildir:write-file! tool
      "#!/bin/sh\n[ \"$*\" = \"lookup service mail account personal-gmail\" ] && printf s3cret\n")
    (mail-test/maildir:run! "chmod" "+x" tool)
    (options:set! mail/send:program
      (list "env" (string-append "PATH=" (mail-test/maildir:home "bin") ":" (getenv "PATH")) "msmtp"))
    (let-values ([(item said server)
                  (send-over-tls "authok" "auth on" "user me@gmail.com"
                    "passwordeval \"secret-tool lookup service mail account personal-gmail\""
                    (string-append "tls_trust_file " (mail-test/sending:certificate)))])
      (check-equal? 'accepted (mail/send:item-state item))
      (check-equal? "AUTH me@gmail.com s3cret" (car (mail-test/sending:envelope server 0)))
      (mail-test/sending:stop! server))
    (options:unset! mail/send:program)))

(test "a reply to the message's end that is neither 250 nor a refusal: unknown"
  (let-values ([(item said) (send-through "299afterdata")])
    (check-ends item said 'unknown "the server did not accept the mail: 299 2.0.0 taken, oddly")))

(test "msmtp's fields are read from the end of its line, after the recipients it writes as given"
  (let-values ([(status server error-text)
                (mail/send:%log-fields
                  (string-append "Dec 09 10:00:00 host=127.0.0.1 tls=off auth=off from=me@gmail.com "
                    "recipients=x'errormsg='cannot,y'smtpmsg='z' smtpstatus=550 smtpmsg='554 no?' "
                    "errormsg='the server sent an empty reply' exitcode=EX_PROTOCOL"))])
    (check-equal? '("550" "554 no?" "the server sent an empty reply") (list status server error-text)))
  (let-values ([(status server error-text)
                (mail/send:%log-fields "host=h recipients=a,b mailsize=10 smtpstatus=250 smtpmsg='250 ok' exitcode=EX_OK")])
    (check-equal? '("250" "250 ok" #f) (list status server error-text))))
