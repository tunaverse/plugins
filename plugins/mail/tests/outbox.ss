(import (tuna) (test) (test-runner) (tables) (options) (hooks) (plugins) (ask)
        (mail store) (mail send) (mail-test maildir) (mail-test sending))

(mail-test/maildir:require-programs! '("msmtp" "python3" "notmuch"))
(mail-test/maildir:sample!)
(mail-test/maildir:hear!)

(define purelymail (tables:ref mail/store:accounts "purelymail"))
(define gmail (tables:ref mail/store:accounts "personal-gmail"))

(define (outbox-file item extension)
  (string-append (plugins:data-folder) "/mail/outbox/" (mail/send:item-id item) extension))

(define (raised-message thunk)
  (guard (c [(message-condition? c) (condition-message c)]) (thunk) #f))

(define (use-server! name . modes)
  (let ([server (apply mail-test/sending:start! name modes)])
    (mail-test/sending:write-msmtprc!
      (list (list "purelymail" "jay@example.org" (mail-test/sending:port server))
            (list "gmail" "me@gmail.com" (mail-test/sending:port server))))
    server))

(define (said-after thunk)
  (mail-test/maildir:forget-said!)
  (let ([v (thunk)]) (values v (mail-test/maildir:said))))

(test "a message taken by the server is filed in its account's sent folder, read, its Bcc kept"
  (let ([server (use-server! "copy" "ok")] [changes '()])
    (let ([note (lambda (q) (set! changes (cons q changes)))])
      (hooks:add! mail/store:changed note)
      (let* ([bytes (mail-test/sending:message "c1@example.org" "Jay B <jay@example.org>" "alice@example.org"
                      (cons "Bcc" "carol@example.org"))]
             [item (mail/send:submit purelymail bytes)])
        (check-equal? 'accepted (mail-test/sending:outcome item))
        (check-equal? '("purelymail/Sent") (mail-test/maildir:message-folders "c1@example.org"))
        (check-equal? '("sent") (mail-test/maildir:message-tags "c1@example.org"))
        (check-equal? bytes (mail-test/maildir:read-file (mail-test/maildir:notmuch-line "search" "--output=files" "id:c1@example.org")))
        (check (member #f changes))
        (check-equal? #f (mail-test/maildir:contains? (mail-test/sending:data server 0) "Bcc")))
      (hooks:remove! mail/store:changed note))
    (mail-test/sending:stop! server)))

(test "Gmail files its own sent mail, so no copy is made"
  (let ([server (use-server! "gmail" "ok")])
    (let ([item (mail/send:submit gmail (mail-test/sending:message "c2@gmail.com" "me@gmail.com" "alice@example.org"))])
      (check-equal? 'accepted (mail-test/sending:outcome item))
      (check-equal? "" (mail-test/maildir:notmuch "search" "--output=files" "--exclude=false" "id:c2@gmail.com")))
    (mail-test/sending:stop! server)))

(test "the message replied to is tagged replied once its reply is taken, and not before"
  (let ([server (use-server! "replied" "rcpt550" "ok")])
    (let ([item (mail/send:submit purelymail (mail-test/sending:message "c3@example.org" "jay@example.org" "alice@example.org")
                  "jay@example.org" '("alice@example.org") "m1@example.org")])
      (check-equal? 'failed (mail-test/sending:outcome item))
      (check-equal? #f (member "replied" (mail-test/maildir:message-tags "m1@example.org")))
      (check-equal? "m1@example.org" (mail/send:item-replying-to item))
      (mail/send:retry item)
      (check-equal? 'accepted (mail-test/sending:outcome item))
      (check (member "replied" (mail-test/maildir:message-tags "m1@example.org"))))
    (mail-test/sending:stop! server)))

(test "a copy that cannot be filed keeps the message, accepted, and retry files it"
  (tables:set! mail/store:accounts "elsewhere"
    (mail/store:account [maildir "purelymail"] [addresses "elsewhere@example.org"] [folders [sent "Sent Items"]]))
  (let ([server (mail-test/sending:start! "copyless" "ok")] [elsewhere (tables:ref mail/store:accounts "elsewhere")])
    (mail-test/sending:write-msmtprc! (list (list "elsewhere" "elsewhere@example.org" (mail-test/sending:port server))))
    (let*-values ([(item) (mail/send:submit elsewhere
                            (mail-test/sending:message "c4@example.org" "elsewhere@example.org" "alice@example.org"))]
                  [(state said) (said-after (lambda () (mail-test/sending:outcome item)))])
      (check-equal? 'accepted state)
      (check (mail-test/maildir:contains? (mail/send:item-error item) "its copy was not filed: "))
      (check-equal? (list "Sending mail…" (string-append "Mail sent; its copy was not filed: "
                                            (substring (mail/send:item-error item) 24 (string-length (mail/send:item-error item)))))
                    said)
      (check-equal? (list item) (mail/send:items (mail/send:state accepted)))
      (check (file-exists? (outbox-file item ".eml")))
      (mail-test/maildir:make-folder! "purelymail/Sent Items")
      (let-values ([(v said) (said-after (lambda () (mail/send:retry item)))])
        (check-equal? '("Filed the sent mail's copy") said))
      (check-equal? '() (mail/send:items))
      (check-equal? #f (file-exists? (outbox-file item ".eml")))
      (check-equal? '("purelymail/Sent Items") (mail-test/maildir:message-folders "c4@example.org"))
      (check-equal? 1 (mail-test/sending:sessions server)))
    (mail-test/sending:stop! server))
  (tables:remove! mail/store:accounts "elsewhere"))

(test "retry sends a failed message again"
  (let ([server (use-server! "retry" "rcpt550" "ok")])
    (let ([item (mail/send:submit gmail (mail-test/sending:message "r1@gmail.com" "me@gmail.com" "alice@example.org"))])
      (check-equal? 'failed (mail-test/sending:outcome item))
      (mail/send:retry item)
      (check-equal? 'queued (mail/send:item-state item))
      (check-equal? #f (mail/send:item-error item))
      (check-equal? 'accepted (mail-test/sending:outcome item))
      (check-equal? 2 (mail-test/sending:sessions server)))
    (mail-test/sending:stop! server)))

(test "retry of a message that may have been sent asks first: no leaves it, yes sends it"
  (let ([server (use-server! "unknown" "dropafterdata" "ok")] [asked '()] [answer #f])
    (options:set! ask:y-or-n-reader (lambda (question) (set! asked (cons question asked)) answer))
    (let ([item (mail/send:submit gmail (mail-test/sending:message "r2@gmail.com" "me@gmail.com" "alice@example.org"))])
      (check-equal? 'unknown (mail-test/sending:outcome item))
      (mail/send:retry item)
      (check-equal? '("This message may have been sent. Send it again?") asked)
      (check-equal? 'unknown (mail/send:item-state item))
      (set! answer #t)
      (mail/send:retry item)
      (check-equal? 'accepted (mail-test/sending:outcome item))
      (check-equal? 2 (length asked))
      (check-equal? 2 (mail-test/sending:sessions server)))
    (options:unset! ask:y-or-n-reader)
    (mail-test/sending:stop! server)))

(test "cancel removes a queued, failed or unknown message with its files; a message being sent stays"
  (let ([server (use-server! "cancel" "hold" "rcpt550" "dropafterdata")])
    (let* ([sending (mail/send:submit gmail (mail-test/sending:message "k1@gmail.com" "me@gmail.com" "alice@example.org"))]
           [queued (mail/send:submit gmail (mail-test/sending:message "k2@gmail.com" "me@gmail.com" "alice@example.org"))])
      (mail-test/sending:wait-until-held! server 0)
      (check-equal? "This message is being sent" (raised-message (lambda () (mail/send:cancel sending))))
      (check-equal? "This message is being sent" (raised-message (lambda () (mail/send:retry sending))))
      (check-equal? "Only a failed or unknown message can be sent again" (raised-message (lambda () (mail/send:retry queued))))
      (mail/send:cancel queued)
      (check-equal? (list sending) (mail/send:items))
      (check-equal? #f (file-exists? (outbox-file queued ".eml")))
      (check-equal? #f (file-exists? (outbox-file queued ".ss")))
      (check-equal? "This message is not in the outbox" (raised-message (lambda () (mail/send:cancel queued))))
      (mail-test/sending:stop! server))
    (let ([server (use-server! "cancel-2" "rcpt550" "dropafterdata")])
      (let* ([failed (mail/send:submit gmail (mail-test/sending:message "k3@gmail.com" "me@gmail.com" "alice@example.org"))]
             [unknown (mail/send:submit gmail (mail-test/sending:message "k4@gmail.com" "me@gmail.com" "alice@example.org"))])
        (check-equal? 'failed (mail-test/sending:outcome failed))
        (check-equal? 'unknown (mail-test/sending:outcome unknown))
        (for-each mail/send:cancel (mail/send:items))
        (check-equal? '() (mail/send:items))
        (check-equal? '() (directory-list (string-append (plugins:data-folder) "/mail/outbox")))
        (check-equal? 2 (mail-test/sending:sessions server)))
      (mail-test/sending:stop! server))))

;; The account's sender waits before it sends, so what a test checks right
;; after submit is not raced by it.
(define held-send #f)

(define (holding-send next item lock)
  (suspend (lambda (resume) (set! held-send resume)))
  (next item lock))

(define (hold-sends!) (advice-add! mail/send:%send! holding-send))

(define (let-sends-go!)
  (advice-remove! mail/send:%send! holding-send)
  (when held-send
    (let ([resume held-send]) (set! held-send #f) (resume void))))

(test "a message whose account is no longer defined fails, naming it"
  (tables:set! mail/store:accounts "gone" (mail/store:account [maildir "gone"] [addresses "gone@example.org"]))
  (hold-sends!)
  (let ([item (mail/send:submit (tables:ref mail/store:accounts "gone")
                (mail-test/sending:message "g1@example.org" "gone@example.org" "alice@example.org"))])
    (tables:remove! mail/store:accounts "gone")
    (let-sends-go!)
    (check-equal? 'failed (mail-test/sending:outcome item))
    (check-equal? "there is no mail account gone" (mail/send:item-error item))
    (check-equal? #f (mail/send:item-account item))
    (mail/send:cancel item)))

(test "a message whose file cannot be read when its turn comes fails, and the account's sender goes on"
  (let ([server (use-server! "unreadable" "gate" "ok")])
    (let* ([first (mail/send:submit gmail (mail-test/sending:message "u1@gmail.com" "me@gmail.com" "alice@example.org"))]
           [second (mail/send:submit gmail (mail-test/sending:message "u2@gmail.com" "me@gmail.com" "alice@example.org"))]
           [third (mail/send:submit gmail (mail-test/sending:message "u3@gmail.com" "me@gmail.com" "alice@example.org"))])
      (mail-test/sending:wait-until-held! server 0)
      (mail-test/maildir:run! "chmod" "000" (outbox-file second ".eml"))
      (mail-test/sending:release! server 0)
      (check-equal? 'accepted (mail-test/sending:outcome first))
      (check-equal? 'failed (mail-test/sending:outcome second))
      (check (mail-test/maildir:contains? (mail/send:item-error second) "the outbox cannot be read: "))
      (check-equal? 'accepted (mail-test/sending:outcome third))
      (check-equal? 2 (mail-test/sending:sessions server))
      (mail/send:cancel second)
      (check-equal? '() (mail/send:items)))
    (mail-test/sending:stop! server)))
