#!tuna
(import (tuna) (test) (test-runner) (tables) (buffers) (document) (mail store) (mail sync) (mail-test maildir))

(mail-test/maildir:require-programs! '("notmuch" "mbsync"))
(mail-test/maildir:sample!)
(mail-test/maildir:hear!)

;; mbsync from one folder of this machine to another, which needs no
;; server, so it runs where the tests' server cannot.
(define far (mail-test/maildir:home "far"))

(define (store name path)
  (format "MaildirStore ~a\nPath ~a/\nInbox ~a/INBOX\nSubFolders Verbatim\n\n" name path path))

(define (channel name from to)
  (format "Channel ~a\nFar :~a:\nNear :~a:\nPatterns *\nSync Pull\nCreate Near\nExpunge Near\nSyncState *\n\n" name from to))

(define (sync!)
  (mail-test/maildir:forget-said!)
  (mail/sync:run)
  (test-runner:wait-until (lambda () (not (mail/sync:running?)))))

(define (sync-lines)
  (let ([d (buffers:document (buffers:find "*mail-sync*"))])
    (mail-test/maildir:split-lines (buffers:text-between d 1 (fx- (document:length d) 1)))))

(for-each (lambda (name) (tables:remove! mail/store:accounts name)) '("personal-gmail" "purelymail"))
(tables:set! mail/store:accounts "near" (mail/store:account [maildir "near"] [addresses "jay@example.org"]))
(mail-test/maildir:run! "mkdir" "-p" (mail-test/maildir:home "Mail" "near"))
(for-each (lambda (sub) (mail-test/maildir:run! "mkdir" "-p" (string-append far "/INBOX/" sub))) '("cur" "new" "tmp"))
(mail-test/maildir:write-file! (string-append far "/INBOX/new/1796400001.1.far")
  (mail-test/maildir:simple-message "far1@example.net" "Sender <s@example.net>" "jay@example.org" "From afar" "Sun, 01 Nov 2026 09:00:00 +0000"))

(test "mbsync brings mail from one local folder to another, where it is found"
  (mail-test/maildir:write-file! (mail-test/maildir:home ".mbsyncrc")
    (string-append (store "far" far) (store "near" (mail-test/maildir:home "Mail" "near")) (channel "afar" "far" "near")))
  (sync!)
  (check-equal? #f (mail/sync:result-message (mail/sync:last-result)))
  (check-equal? '("near/INBOX") (mail-test/maildir:message-folders "far1@example.net"))
  (check-equal? "Mail synced: 1 unread in the inbox" (mail-test/maildir:last-said))
  (check (member "Channel afar" (sync-lines))))

(test "a failing channel is named above mbsync's line, which is the one said"
  (mail-test/maildir:write-file! (mail-test/maildir:home ".mbsyncrc")
    (string-append (store "gone" (mail-test/maildir:home "nowhere")) (store "near" (mail-test/maildir:home "Mail" "near"))
      (channel "broken" "gone" "near")))
  (sync!)
  (let ([failure (mail/sync:result-message (mail/sync:last-result))])
    (check (mail-test/maildir:contains? failure "nowhere"))
    (check-equal? (string-append "Mail sync failed: " failure) (mail-test/maildir:last-said))
    (check (member failure (or (member "Channel broken" (sync-lines)) '())))))
