#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (plugins) (mail store) (mail send) (mail-test maildir))

(mail-test/maildir:sample!)
(mail-test/maildir:hear!)

(define before (map (lambda (item) (list (mail/send:item-state item) (mail/send:item-error item))) (mail/send:items)))

(test "the message is kept as sent, its copy not filed, and retry files it"
  (check-equal? '((accepted "its copy is not in Sent: Tuna ended before it was filed")) before)
  (mail/send:retry (car (mail/send:items)))
  (check-equal? '("Filed the sent mail's copy") (mail-test/maildir:said))
  (check-equal? '() (mail/send:items))
  (check-equal? '("purelymail/Sent") (mail-test/maildir:message-folders "copy@example.org")))

(test "a message without its state and a temporary a crash left are deleted"
  (test-runner:wait-until
    (lambda () (null? (filter (lambda (name) (mail-test/maildir:contains? name "1796000000"))
                              (directory-list (string-append (plugins:data-folder) "/mail/outbox")))))))
