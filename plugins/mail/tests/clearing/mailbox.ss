#!tuna
(import (tuna) (mail store) (mail-test maildir) (mail-test two-clearing))

(mail-test/maildir:sample!)
(for-each
  (lambda (id)
    (mail-test/maildir:add-message! "purelymail/INBOX"
      (mail-test/maildir:simple-message id "Ann <ann@example.net>" "jay@example.org" id "Tue, 08 Dec 2026 09:00:00 +0000")))
  mail-test/two-clearing:ids)
(mail-test/maildir:notmuch "new")
