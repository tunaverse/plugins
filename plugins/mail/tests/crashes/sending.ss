#!tuna
(import (tuna) (test-runner) (tables) (options) (ask) (mail store) (mail disk) (mail send) (mail-test maildir) (mail-test sending))

(options:set! ask:message-writer (lambda (text) (void)))
(mail-test/maildir:notmuch-config!)
(mail-test/maildir:make-folder! "purelymail/Sent")
(mail-test/maildir:notmuch "new")
(mail-test/maildir:use-accounts!)

(define-values (account address point)
  (apply values (get-datum (open-string-input-port (utf8->string (mail-test/maildir:read-file (mail-test/maildir:home "point")))))))

(define (at! name) (when (string=? name point) (mail-test/sending:kill-tuna!)))

(define accepted-written? #f)

(advice-add! mail/disk:write-file!
  (lambda (next path bytes)
    (let ([has? (lambda (text) (mail-test/maildir:contains? (utf8->string bytes) text))])
      (cond
        [(string=? (path-extension path) "eml") (next path bytes) (at! "once the message is written")]
        [(has? "(state . queued)") (next path bytes) (at! "once it is queued")]
        [(has? "(state . submitting)") (next path bytes) (at! "before it is sent")]
        [accepted-written? (at! "once its copy is filed") (next path bytes) (at! "once the copy is written down")]
        [else
         (set! accepted-written? #t)
         (at! "once the server has it")
         (next path bytes)
         (at! "once that is written")]))))

(advice-add! mail/disk:delete-tree!
  (lambda (next path)
    (next path)
    (at! "with half its draft deleted")))

(advice-add! mail/send:%delete-files!
  (lambda (next item)
    (at! "once its draft is deleted")
    (delete-file (mail/send:%path item ".eml") #t)
    (at! "with half its item deleted")
    (next item)))

(mail-test/sending:outcome
  (mail/send:submit (tables:ref mail/store:accounts account)
    (mail-test/sending:message "crash@example.org" address "bob@example.org")
    address '("bob@example.org") #f (mail-test/sending:make-draft! "crash")))
