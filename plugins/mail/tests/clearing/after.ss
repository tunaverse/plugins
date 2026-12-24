#!tuna
(import (tuna) (test) (options) (mail) (mail store) (mail sync) (mail-test maildir) (mail-test screens))

(mail-test/maildir:use-accounts!)
(options:set! mail/sync:command #f)

(define (files) (length (mail-test/maildir:folder-files "purelymail/Archive")))

(test "the messages are in the archive, though notmuch does not know"
  (check-equal? 2 (files))
  (check-equal? '("purelymail/INBOX") (mail-test/maildir:message-folders "m4@shop.example")))

(test "M-x mail shows an inbox without them"
  (mail:mail)
  (mail-test/screens:wait-until (lambda () (not (member "Shop Sale" (mail-test/screens:lines)))))
  (check-equal? #f (member "Dan Report" (mail-test/screens:lines)))
  (check-equal? '("purelymail/Archive") (mail-test/maildir:message-folders "m4@shop.example")))
