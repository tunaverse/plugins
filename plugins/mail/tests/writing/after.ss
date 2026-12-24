#!tuna
(import (tuna) (test) (test-runner) (options) (mail) (mail store) (mail send) (mail sync) (mail compose) (mail-test maildir) (mail-test sending) (mail-test writing))

(mail-test/writing:use-accounts!)
(options:set! mail/sync:command #f)
(mail-test/maildir:notmuch "new")

(define expected (get-datum (open-string-input-port (utf8->string (mail-test/maildir:read-file (mail-test/maildir:home "expected"))))))

(define (holding folder)
  (length (filter (lambda (name) (mail-test/maildir:contains? (utf8->string (mail-test/maildir:read-file (format "~a/~a/~a" (mail-test/maildir:mail-root) folder name))) "Words to keep"))
                  (mail-test/maildir:folder-files folder))))

(define (kept? folder) (mail-test/maildir:contains? (mail-test/writing:file-text folder) "Words to keep"))

(define (found) (list (length (filter kept? (mail/compose:drafts))) (holding "purelymail/Drafts") (holding "purelymail/Sent") (length (mail-test/writing:folders))))

(test "the draft is where it should be, and no folder of a draft is left without one"
  (test-runner:wait-for-value expected found))
