#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (options) (mail) (mail store) (mail send) (mail sync) (mail compose)
        (mail-test maildir) (mail-test screens) (mail-test writing))

(mail-test/writing:use-accounts!)
(options:set! mail/sync:command #f)

(test "the other is told, for each way to end the draft"
  (mail/compose:visit! (car (mail/compose:drafts)))
  (test-user:settle)
  (for-each (lambda (keys) (check-equal? "This draft is being sent" (mail-test/screens:refused-by keys))) '("C-c C-c" "C-c C-p" "C-c C-k"))
  (mail-test/maildir:write-file! (mail-test/maildir:home "refused") ""))
