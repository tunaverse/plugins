#!tuna
(import (tuna) (test) (test-runner) (tables) (plugins) (mail store) (mail disk) (mail send) (mail-test maildir) (mail-test sending))

(mail-test/maildir:require-programs! '("msmtp" "python3"))
(mail-test/maildir:hear!)

(tables:set! mail/store:accounts "personal-gmail"
  (mail/store:account [maildir "personal-gmail"] [addresses "me@gmail.com"] [preset gmail]))

(define gmail (tables:ref mail/store:accounts "personal-gmail"))

;; A write of a queued state for the watched file waits until the test
;; opens the gate, standing for a flush to a slow disk.
(define gate (make-mutex))
(define gate-moved (make-condition))
(define watched #f)
(define held? #f)
(define open? #f)
(define landed '())

(define (written-state bytes)
  (find (lambda (s) (mail-test/maildir:contains? (utf8->string bytes) (format "(state . ~a)" s)))
        '(queued submitting accepted failed unknown)))

(advice-add! mail/disk:write-file!
  (lambda (next path bytes)
    (let ([mine? (and watched (string=? path watched))])
      (when (and mine? (eq? (written-state bytes) 'queued))
        (with-mutex gate
          (set! held? #t)
          (let wait () (unless open? (condition-wait gate-moved gate) (wait)))))
      (next path bytes)
      (when mine? (with-mutex gate (set! landed (cons (written-state bytes) landed)))))))

(define (outbox-file item extension)
  (string-append (plugins:data-folder) "/mail/outbox/" (mail/send:item-id item) extension))

(test "a retry's write of queued lands before the run that sends it writes submitting"
  (let ([server (mail-test/sending:start! "ordering" "rcpt550" "gate" "ok")])
    (mail-test/sending:write-msmtprc! (list (list "personal" "me@gmail.com" (mail-test/sending:port server))))
    (let ([x (mail/send:submit gmail (mail-test/sending:message "x@gmail.com" "me@gmail.com" "bob@example.org"))])
      (check-equal? 'failed (mail-test/sending:outcome x))
      (let ([y (mail/send:submit gmail (mail-test/sending:message "y@gmail.com" "me@gmail.com" "bob@example.org"))])
        (mail-test/sending:wait-until-held! server 1)
        (set! watched (outbox-file x ".ss"))
        (set! landed '())
        (let ([retrying (spawn-task (lambda (restore) (mail/send:retry x)))])
          (test-runner:wait-until (lambda () (with-mutex gate held?)))
          (mail-test/sending:release! server 1)
          (check-equal? 'accepted (mail-test/sending:outcome y))
          (check-equal? 'failed (mail/send:item-state x))
          (check-equal? 2 (mail-test/sending:sessions server))
          (with-mutex gate (set! open? #t) (condition-broadcast gate-moved))
          (test-runner:join retrying)
          (check-equal? 'accepted (mail-test/sending:outcome x))
          (check-equal? '(queued submitting accepted) (reverse (with-mutex gate landed)))
          (check-equal? 3 (mail-test/sending:sessions server)))))
    (mail-test/sending:stop! server)))
