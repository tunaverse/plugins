#!tuna
(import (tuna) (test) (test-runner) (tables) (options) (hooks) (plugins)
        (mail store) (mail send) (only (mail html) clean-text) (mail-test maildir) (mail-test sending))

(mail-test/maildir:require-programs! '("msmtp" "python3"))
(mail-test/maildir:hear!)

(tables:set! mail/store:accounts "personal-gmail"
  (mail/store:account [maildir "personal-gmail"] [addresses "me@gmail.com" "me@googlemail.com"] [preset gmail]))
(tables:set! mail/store:accounts "work-gmail"
  (mail/store:account [maildir "work-gmail"] [addresses "work@gmail.com"] [preset gmail]))

(define personal (tables:ref mail/store:accounts "personal-gmail"))
(define work (tables:ref mail/store:accounts "work-gmail"))

(define (outbox-file item extension)
  (string-append (plugins:data-folder) "/mail/outbox/" (mail/send:item-id item) extension))

(define (raised-message thunk)
  (guard (c [(message-condition? c) (condition-message c)]) (thunk) #f))

(define fake (mail-test/maildir:home "fake-msmtp"))

(mail-test/maildir:write-file! fake
  "#!/bin/sh\nprintf '%s\\n' \"$@\" > \"$HOME/argv\"\nprintf '%s' \"$LC_ALL\" > \"$HOME/lc-all\"\ncat > \"$HOME/stdin\"\n")
(mail-test/maildir:run! "chmod" "+x" fake)

(define (fake-run thunk)
  (options:set! mail/send:program (list fake "--file=/dev/null"))
  (let ([item (thunk)])
    (check-equal? 'accepted (mail-test/sending:outcome item))
    (options:unset! mail/send:program)
    (mail-test/maildir:forget-said!)
    (values (mail-test/maildir:split-lines (utf8->string (mail-test/maildir:read-file (mail-test/maildir:home "argv"))))
            (mail-test/maildir:read-file (mail-test/maildir:home "stdin"))
            (utf8->string (mail-test/maildir:read-file (mail-test/maildir:home "lc-all"))))))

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

(test "submit freezes the message on disk, queued, before it returns"
  (options:set! mail/send:program (list fake))
  (hold-sends!)
  (let* ([bytes (mail-test/sending:message "f1@gmail.com" "me@gmail.com" "bob@example.org")]
         [item (mail/send:submit personal bytes "me@gmail.com" '("bob@example.org") #f #f)])
    (check-equal? 'queued (mail/send:item-state item))
    (check-equal? (list item) (mail/send:items))
    (check-equal? (list item) (mail/send:items (mail/send:state queued)))
    (check-equal? bytes (mail/send:item-bytes item))
    (check-equal? bytes (mail-test/maildir:read-file (outbox-file item ".eml")))
    (check (file-exists? (outbox-file item ".ss")))
    (check-equal? "-rw-------" (substring (mail-test/maildir:run! "ls" "-l" (outbox-file item ".eml")) 0 10))
    (check-equal? personal (mail/send:item-account item))
    (check-equal? "me@gmail.com" (mail/send:item-sender item))
    (check-equal? '("bob@example.org") (mail/send:item-recipients item))
    (check-equal? #f (mail/send:item-replying-to item))
    (check-equal? #f (mail/send:item-error item))
    (check (<= (- (time-second (current-time)) (mail/send:item-submitted item)) 60))
    (let-sends-go!)
    (check-equal? 'accepted (mail-test/sending:outcome item))
    (check-equal? '() (mail/send:items))
    (check-equal? #f (file-exists? (outbox-file item ".eml")))
    (check-equal? #f (file-exists? (outbox-file item ".ss"))))
  (options:unset! mail/send:program)
  (mail-test/maildir:forget-said!))

(test "the program gets the timeout, the sender and the recipients as arguments, the message on standard input, and the C locale"
  (let ([bytes (mail-test/sending:message "f2@gmail.com" "me@gmail.com" "bob@example.org")])
    (let-values ([(argv stdin locale)
                  (fake-run (lambda () (mail/send:submit personal bytes "me@googlemail.com" '("bob@example.org" "-carol@example.org") #f #f)))])
      (check-equal? '("--file=/dev/null" "--timeout=600" "--logfile=-" "--from=me@googlemail.com" "--remove-bcc-headers=on"
                      "--" "bob@example.org" "-carol@example.org")
                    argv)
      (check-equal? bytes stdin)
      (check-equal? "C" locale))))

(test "with no sender or recipients given, the account's first address sends and msmtp reads the recipients from the message"
  (let-values ([(argv stdin locale)
                (fake-run (lambda () (mail/send:submit personal (mail-test/sending:message "f3@gmail.com" "me@gmail.com" "bob@example.org"))))])
    (check-equal? '("--file=/dev/null" "--timeout=600" "--logfile=-" "--from=me@gmail.com" "--remove-bcc-headers=on" "-t") argv)))

(test "msmtp sends to the To, Cc and Bcc of the message, and the Bcc line never reaches the server, whatever msmtprc says"
  (let ([server (mail-test/sending:start! "headers" "ok")])
    (mail-test/sending:write-msmtprc!
      (list (list "gmail" "me@gmail.com" (mail-test/sending:port server) "remove_bcc_headers off")))
    (let* ([bytes (mail-test/sending:message "f4@gmail.com" "me@gmail.com" "bob@example.org"
                    (cons "Cc" "Carol <carol@example.org>") (cons "Bcc" "dan@example.org,\r\n eve@example.org"))]
           [item (mail/send:submit personal bytes)])
      (check-equal? 'accepted (mail-test/sending:outcome item))
      (check-equal? '("MAIL FROM:<me@gmail.com>" "RCPT TO:<bob@example.org>" "RCPT TO:<carol@example.org>"
                      "RCPT TO:<dan@example.org>" "RCPT TO:<eve@example.org>")
                    (mail-test/sending:envelope server 0))
      (let ([sent (mail-test/sending:data server 0)])
        (check (mail-test/maildir:contains? sent "Cc: Carol <carol@example.org>"))
        (check-equal? #f (mail-test/maildir:contains? sent "Bcc"))
        (check-equal? #f (mail-test/maildir:contains? sent "eve@example.org"))))
    (mail-test/sending:stop! server))
  (mail-test/maildir:forget-said!))

(test "recipients given are the envelope, and a Bcc line is still removed"
  (let ([server (mail-test/sending:start! "given" "ok")])
    (mail-test/sending:write-msmtprc! (list (list "gmail" "me@gmail.com" (mail-test/sending:port server))))
    (let* ([bytes (mail-test/sending:message "f5@gmail.com" "me@gmail.com" "bob@example.org" (cons "Bcc" "dan@example.org"))]
           [item (mail/send:submit personal bytes "me@gmail.com" '("bob@example.org" "dan@example.org") #f #f)])
      (check-equal? 'accepted (mail-test/sending:outcome item))
      (check-equal? '("MAIL FROM:<me@gmail.com>" "RCPT TO:<bob@example.org>" "RCPT TO:<dan@example.org>")
                    (mail-test/sending:envelope server 0))
      (check-equal? #f (mail-test/maildir:contains? (mail-test/sending:data server 0) "Bcc")))
    (mail-test/sending:stop! server))
  (mail-test/maildir:forget-said!))

(test "submit refuses what it cannot send"
  (let ([good (mail-test/sending:message "f6@gmail.com" "me@gmail.com" "bob@example.org")])
    (check-equal? "a message to send needs a Message-ID"
      (raised-message (lambda () (mail/send:submit personal (string->utf8 "From: me@gmail.com\r\nDate: Wed, 09 Dec 2026 10:00:00 +0000\r\n\r\nhi\r\n")))))
    (check-equal? "a message to send needs a Date"
      (raised-message (lambda () (mail/send:submit personal (string->utf8 "Message-ID: <x@y>\n\nDate: in the body\n")))))
    (check-equal? "stranger@example.org is not an address of personal-gmail"
      (raised-message (lambda () (mail/send:submit personal good "stranger@example.org" #f #f #f))))
    (check-equal? "not an account of mail/store:accounts"
      (raised-message (lambda () (mail/send:submit (mail/store:account [maildir "x"] [addresses "x@example.org"]) good))))
    (check-equal? "not #f or a non-empty list of addresses"
      (raised-message (lambda () (mail/send:submit personal good "me@gmail.com" '() #f #f))))
    (for-each
      (lambda (wrong)
        (check-equal? (string-append "not an address: " (clean-text wrong))
          (raised-message (lambda () (mail/send:submit personal good "me@gmail.com" (list "bob@example.org" wrong) #f #f)))))
      '("bob" "@example.org" "bob@" "bob smith@example.org" "bob@example.org\nRCPT TO:<x@example.org>" "bob@example.org\x7f;"
        "bob\x202e;@example.org" "" "bob@example.org,eve@example.org" "\"a,b\"@example.org" "Bob<bob@example.org>" "bob(@)example.org"))
    (check-equal? "not an address: bob evil@example.org"
      (raised-message (lambda () (mail/send:submit personal good "me@gmail.com" '("bob\n\x202e;evil@example.org") #f #f))))
    (check-equal? "not a bytevector" (raised-message (lambda () (mail/send:submit personal "text"))))
    (check-equal? '() (mail/send:items))))

(test "one message at a time per account, and accounts side by side"
  (let ([held (mail-test/sending:start! "held" "hold")] [quick (mail-test/sending:start! "quick" "ok")])
    (mail-test/sending:write-msmtprc!
      (list (list "personal" "me@gmail.com" (mail-test/sending:port held))
            (list "work" "work@gmail.com" (mail-test/sending:port quick))))
    (let* ([first (mail/send:submit personal (mail-test/sending:message "p1@gmail.com" "me@gmail.com" "bob@example.org"))]
           [second (mail/send:submit personal (mail-test/sending:message "p2@gmail.com" "me@gmail.com" "bob@example.org"))]
           [other (mail/send:submit work (mail-test/sending:message "w1@gmail.com" "work@gmail.com" "bob@example.org"))])
      (check-equal? 'accepted (mail-test/sending:outcome other))
      (mail-test/sending:wait-until-held! held 0)
      (check-equal? 'submitting (mail/send:item-state first))
      (check-equal? 'queued (mail/send:item-state second))
      (check-equal? (list first second) (mail/send:items))
      (mail-test/sending:stop! held)
      (check-equal? 'unknown (mail-test/sending:outcome first))
      (check-equal? "the server sent an empty reply" (mail/send:item-error first))
      (check-equal? 'failed (mail-test/sending:outcome second))
      (check (mail-test/maildir:contains? (mail/send:item-error second) "Connection refused"))
      (for-each mail/send:cancel (list first second)))
    (mail-test/sending:stop! quick))
  (mail-test/maildir:forget-said!))

(test "changed is called at each change of the outbox, the item's state being what it says"
  (let* ([seen '()]
         [note (lambda ()
                 (let ([states (map (lambda (item) (list (mail/send:item-state item) (and (mail/send:item-error item) #t))) (mail/send:items))])
                   (unless (and (pair? seen) (equal? states (car seen))) (set! seen (cons states seen)))))]
         [seen-during (lambda (thunk) (set! seen '()) (thunk) (reverse seen))]
         [server (mail-test/sending:start! "hooks" "ok" "rcpt550" "dropafterdata" "ok")])
    (define (send id) (mail/send:submit personal (mail-test/sending:message id "me@gmail.com" "bob@example.org")))
    (mail-test/sending:write-msmtprc! (list (list "gmail" "me@gmail.com" (mail-test/sending:port server))))
    (hooks:add! mail/send:changed note)
    (check-equal? '(((queued #f)) ((submitting #f)) ())
      (seen-during (lambda () (mail-test/sending:outcome (send "h1@gmail.com")))))
    (check-equal? '(((queued #f)) ((submitting #f)) ((failed #t)) ())
      (seen-during (lambda () (let ([item (send "h2@gmail.com")]) (mail-test/sending:outcome item) (mail/send:cancel item)))))
    (check-equal? '(((queued #f)) ((submitting #f)) ((unknown #t)) ((queued #f)) ((submitting #f)) ())
      (seen-during
        (lambda ()
          (let ([item (send "h3@gmail.com")]) (mail-test/sending:outcome item) (mail/send:retry item) (mail-test/sending:outcome item)))))
    (hooks:remove! mail/send:changed note)
    (mail-test/sending:stop! server))
  (mail-test/maildir:forget-said!))
