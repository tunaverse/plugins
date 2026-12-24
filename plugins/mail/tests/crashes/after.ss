#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (mail store) (mail send) (mail-test maildir) (mail-test sending))

(options:set! ask:message-writer (lambda (text) (void)))
(mail-test/maildir:use-accounts!)

(define expected (get-datum (open-string-input-port (utf8->string (mail-test/maildir:read-file (mail-test/maildir:home "expected"))))))

(define draft (mail-test/sending:draft-path "crash"))

(define (found)
  (let ([item (mail/send:draft-item draft)])
    (list (map mail/send:item-state (mail/send:items)) (and item (mail/send:item-state item)) (file-exists? draft)
          (length (mail-test/maildir:folder-files "purelymail/Sent")))))

(define (outbox-files)
  (filter (lambda (name) (not (string=? (path-extension name) "lock")))
          (directory-list (mail-test/maildir:home ".local" "share" "tuna" "mail" "outbox"))))

(test "the outbox, the draft and the sent folder are as expected, and no file is left of what has gone"
  (for-each mail-test/sending:outcome (mail/send:items))
  (test-runner:wait-for-value expected found)
  (test-runner:wait-for-value (fx* 2 (length (mail/send:items))) (lambda () (length (outbox-files)))))
