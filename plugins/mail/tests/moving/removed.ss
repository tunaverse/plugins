#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (mail accounts) (mail-test maildir) (mail-test kept))

(options:set! ask:message-writer (lambda (text) (void)))
(mail-test/kept:stub-mbsync!)

(define (path . parts) (apply string-append mail-test/kept:old (map (lambda (p) (string-append "/" p)) parts)))

(test "no part of the removed account's mail stands under its name, where a fetch would match the server to it"
  (check-equal? #f (file-exists? (path (car mail-test/kept:addresses)))))

(test "the next start knows the other account alone, whose mail is whole, and clears the rest away"
  (mail/accounts:prepared!)
  (mail-test/kept:wait-until-fetched!)
  (check-equal? (cdr mail-test/kept:addresses) (map mail/accounts:address (mail/accounts:all)))
  (check-equal? #f (file-exists? (path ".tuna-leaving")))
  (check-equal? 20 (length (directory-list (path (cadr mail-test/kept:addresses) "INBOX" "new")))))
