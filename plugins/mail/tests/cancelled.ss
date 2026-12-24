#!tuna
(import (tuna) (test) (test-runner) (tables) (plugins) (mail store) (mail disk) (mail send) (mail-test maildir) (mail-test sending))

(mail-test/maildir:require-programs! '("msmtp" "python3"))
(mail-test/maildir:hear!)

(tables:set! mail/store:accounts "personal-gmail"
  (mail/store:account [maildir "personal-gmail"] [addresses "me@gmail.com"] [preset gmail]))

(define gmail (tables:ref mail/store:accounts "personal-gmail"))

;; The message's write waits until the test opens the gate, so the
;; caller is paused in submit when it is cancelled.
(define gate (make-mutex))
(define gate-moved (make-condition))
(define held? #f)
(define open? #f)

(advice-add! mail/disk:write-file!
  (lambda (next path bytes)
    (when (mail-test/maildir:contains? path ".eml")
      (with-mutex gate
        (set! held? #t)
        (let wait () (unless open? (condition-wait gate-moved gate) (wait)))))
    (next path bytes)))

(test "a submit whose caller is cancelled while it writes still sends the message, now"
  (let ([server (mail-test/sending:start! "cancelled" "ok")])
    (mail-test/sending:write-msmtprc! (list (list "personal" "me@gmail.com" (mail-test/sending:port server))))
    (let ([submitting (spawn-task
                        (lambda (restore)
                          (mail/send:submit gmail (mail-test/sending:message "c@gmail.com" "me@gmail.com" "bob@example.org"))))])
      (test-runner:wait-until (lambda () (with-mutex gate held?)) (lambda () (task-state submitting)))
      (cancel-task submitting 'quit)
      (with-mutex gate (set! open? #t) (condition-broadcast gate-moved))
      (let-values ([(how reason) (join-task submitting)])
        (check-equal? 'cancelled how))
      (test-runner:wait-until (lambda () (pair? (mail/send:items)))
        (lambda () (list (task-state submitting) (directory-list (string-append (plugins:data-folder) "/mail/outbox")))))
      (let ([item (car (mail/send:items))])
        (check-equal? 'accepted (mail-test/sending:outcome item))
        (check (mail-test/maildir:contains? (mail-test/sending:data server 0) "<c@gmail.com>"))
        (check-equal? '("Sending mail…" "Mail sent") (mail-test/maildir:said))))
    (check-equal? 1 (mail-test/sending:sessions server))
    (mail-test/sending:stop! server)))
