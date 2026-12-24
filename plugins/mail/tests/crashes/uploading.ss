#!tuna
(import (tuna) (test-runner) (tables) (options) (ask) (mail store) (mail send) (mail-test maildir) (mail-test sending))

(options:set! ask:message-writer (lambda (text) (void)))
(mail-test/maildir:use-accounts!)
(mail/send:submit (tables:ref mail/store:accounts "personal-gmail")
  (mail-test/sending:large-message "upload@gmail.com" "me@gmail.com" "bob@example.org"))
(test-runner:wait-until
  (lambda () (file-exists? (string-append (path-parent (getenv "HOME")) "/smtp-uploading/session-0.held"))))
(mail-test/sending:kill-tuna!)
