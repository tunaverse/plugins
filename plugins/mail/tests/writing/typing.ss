#!tuna
(import (tuna) (test-runner) (test-user) (options) (buffers) (undo-log) (mail) (mail store) (mail sync) (mail compose)
        (mail-test maildir) (mail-test sending) (mail-test screens) (mail-test writing))

(mail-test/maildir:sample!)
(mail-test/writing:use-accounts!)
(options:set! mail/sync:command #f)
(options:set! undo-log:keep-log? (lambda (path) #t))

(define (on-disk? text folder)
  (not (string=? "" (mail-test/maildir:run! "sh" "-c" (format "grep -rl '~a' '~a' || true" text (mail-test/maildir:home ".local" "share" "tuna" folder))))))

(mail:compose)
(test-user:settle)
(test-user:type! "dee")
(test-user:settle)
;; In one edit, so that the log holds it in one piece.
(mail-test/writing:replace! "dee\n" "dee\nnever saved\n")
(test-runner:wait-until (lambda () (and (on-disk? "never saved" "undo-log") (on-disk? "tunamail" "saved"))))
(mail-test/sending:kill-tuna!)
