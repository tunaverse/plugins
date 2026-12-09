(import (tuna) (test) (test-runner) (mail store) (mail-test maildir))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(mail-test/maildir:hear!)

(define list-buffer (mail-test/maildir:list-buffer))

(define (thread query) (mail-test/maildir:thread-of query))

(define (at! . queries) (mail-test/maildir:point-at! (map thread queries)))

(define (folders id) (mail-test/maildir:message-folders id))

(define (file-in folder id)
  (find (lambda (f) (mail-test/maildir:contains? f (string-append "/" folder "/")))
        (mail-test/maildir:split-lines (mail-test/maildir:notmuch "search" "--output=files" "--exclude=false" (string-append "id:" id)))))

(define (both! id subject)
  (let ([text (mail-test/maildir:simple-message id "Gail <gail@example.com>" "me@gmail.com" subject "Wed, 09 Dec 2026 09:00:00 +0000")])
    (mail-test/maildir:add-message! "personal-gmail/INBOX" text)
    (mail-test/maildir:add-message! "personal-gmail/[Gmail]/All Mail" text)))

(define (modified path) (time-second (file-modification-time path)))

(both! "g6@example.com" "Trashed later")
(mail-test/maildir:add-message! "personal-gmail/INBOX"
  (mail-test/maildir:simple-message "g5@example.com" "Gail <gail@example.com>" "me@gmail.com" "Only here" "Wed, 09 Dec 2026 10:00:00 +0000"))
(mail-test/maildir:notmuch "new")

(test "archive on a removing account deletes each inbox file whose message has another copy outside drafts, trash and spam"
  (at! "id:g1@example.com")
  (mail/store:archive list-buffer)
  (check-equal? '("personal-gmail/[Gmail]/All Mail") (folders "g1@example.com"))
  (check-equal? "Archived 1 thread" (mail-test/maildir:last-said))
  (check-equal? '() (mail/store:search (string-append "id:g1@example.com and (" (mail/store:role-query (mail/store:role inbox)) ")")))
  (check-equal? 1 (length (mail/store:search (string-append "id:g1@example.com and (" (mail/store:role-query (mail/store:role archive)) ")")))))

(test "a message whose only file is its inbox file keeps it, and the echo says so"
  (at! "id:g5@example.com")
  (mail/store:archive list-buffer)
  (check-equal? '("personal-gmail/INBOX") (folders "g5@example.com"))
  (check-equal? "Archived 1 thread; 1 message has no other copy and stays in the inbox" (mail-test/maildir:last-said)))

(test "undo of a removing archive copies a kept file back into the inbox; a message trashed on the web since stays in the trash"
  (at! "id:g1@example.com" "id:g6@example.com")
  (mail/store:unarchive list-buffer)
  (mail/store:archive list-buffer)
  (let ([all-mail (file-in "personal-gmail/[Gmail]/All Mail" "g6@example.com")])
    (mail-test/maildir:make-folder! "personal-gmail/[Gmail]/Trash")
    (rename-file all-mail (string-append (mail-test/maildir:mail-root) "/personal-gmail/[Gmail]/Trash/cur/" (path-last all-mail) ":2,")))
  (let ([source (file-in "personal-gmail/[Gmail]/All Mail" "g1@example.com")])
    (mail-test/maildir:run! "touch" "-t" "202611010900" source)
    (mail/store:undo list-buffer)
    (check-equal? '("personal-gmail/INBOX" "personal-gmail/[Gmail]/All Mail") (folders "g1@example.com"))
    (check-equal? (modified source) (modified (file-in "personal-gmail/INBOX" "g1@example.com"))))
  (check-equal? '("personal-gmail/[Gmail]/Trash") (folders "g6@example.com")))

(test "unarchive on a removing account copies a kept file into the inbox, and leaves a message with none"
  (at! "id:g1@example.com")
  (mail/store:archive list-buffer)
  (at! "id:g1@example.com" "id:g6@example.com")
  (mail/store:unarchive list-buffer)
  (check-equal? '("personal-gmail/INBOX" "personal-gmail/[Gmail]/All Mail") (folders "g1@example.com"))
  (check-equal? '("personal-gmail/[Gmail]/Trash") (folders "g6@example.com"))
  (check-equal? "Moved 2 threads to the inbox" (mail-test/maildir:last-said)))

(test "delete on Gmail moves the inbox file to the trash, keeping the All Mail copy, and searches leave the message out"
  (at! "id:g1@example.com")
  (mail/store:delete list-buffer)
  (check-equal? '("personal-gmail/[Gmail]/All Mail" "personal-gmail/[Gmail]/Trash") (folders "g1@example.com"))
  (check-equal? '() (mail/store:search "id:g1@example.com")))

(test "spam on Gmail moves the inbox file to the spam folder"
  (at! "id:g5@example.com")
  (mail/store:spam list-buffer)
  (check-equal? '("personal-gmail/[Gmail]/Spam") (folders "g5@example.com")))

(test "archive on a removing account deletes an inbox file mbsync renamed since the last index"
  (at! "id:g1@example.com")
  (mail/store:unarchive list-buffer)
  (mail-test/maildir:notmuch "new")
  (let ([inbox (file-in "personal-gmail/INBOX" "g1@example.com")])
    (rename-file inbox (string-append (path-parent inbox) "/renamed-" (path-last inbox))))
  (mail/store:archive list-buffer)
  (check-equal? "Archived 1 thread" (mail-test/maildir:last-said))
  (check-equal? '("personal-gmail/[Gmail]/All Mail" "personal-gmail/[Gmail]/Trash") (folders "g1@example.com")))
