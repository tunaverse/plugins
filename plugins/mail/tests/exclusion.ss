(import (tuna) (test) (test-runner) (tables) (mail store) (mail-test maildir))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)

(define (subjects threads) (map mail/store:thread-subject threads))

(define (inbox-ids)
  (list-sort string<?
    (apply append (map (lambda (t) (map mail/store:message-id (mail/store:show (mail/store:thread-id t) (mail/store:role-query (mail/store:role inbox)))))
                       (mail/store:search (mail/store:role-query (mail/store:role inbox)))))))

(define (file-in folder id)
  (find (lambda (f) (mail-test/maildir:contains? f (string-append "/" folder "/")))
        (mail-test/maildir:split-lines (mail-test/maildir:notmuch "search" "--output=files" "--exclude=false" (string-append "id:" id)))))

(define (move-elsewhere! id from to)
  (let ([path (file-in from id)])
    (mail-test/maildir:make-folder! to)
    (rename-file path (string-append (mail-test/maildir:mail-root) "/" to "/cur/" (path-last path) (if (mail-test/maildir:contains? path ":2,") "" ":2,")))))

(define (tag-sets) (mail-test/maildir:notmuch "dump" "--format=batch-tag"))

(test "a thread whose only matching message is in a trash or spam folder is left out, unless excluded mail is asked for"
  (check-equal? '() (mail/store:search "subject:receipt"))
  (check-equal? '("Old receipt") (subjects (mail/store:search "subject:receipt" (mail/store:search-settings show-excluded))))
  (check-equal? '() (mail/store:search "subject:won"))
  (let ([t (car (mail/store:search "from:gail"))])
    (check-equal? 2 (mail/store:thread-matched t))
    (check-equal? 3 (mail/store:thread-total t))))

(test "a message tagged by the user's notmuch exclusion is left out too"
  (mail-test/maildir:notmuch "tag" "+deleted" "--" "id:m4@shop.example")
  (check-equal? '() (mail/store:search "id:m4@shop.example"))
  (check-equal? '("Sale") (subjects (mail/store:search "id:m4@shop.example" (mail/store:search-settings show-excluded))))
  (mail-test/maildir:notmuch "tag" "-deleted" "--" "id:m4@shop.example"))

(test "moves made outside Tuna and indexed by a notmuch new outside it show at the next search, and Tuna writes no tag"
  (move-elsewhere! "m8@example.org" "purelymail/Trash" "purelymail/INBOX")
  (mail-test/maildir:add-message! "personal-gmail/[Gmail]/Spam"
    (mail-test/maildir:simple-message "spam2@scam.biz" "Prize <prize@scam.biz>" "me@gmail.com" "Prize" "Tue, 08 Dec 2026 09:00:00 +0000"))
  (move-elsewhere! "g1@example.com" "personal-gmail/INBOX" "personal-gmail/[Gmail]/Trash")
  (mail-test/maildir:notmuch "new")
  (let ([tags (tag-sets)])
    (check (member "m8@example.org" (inbox-ids)))
    (check-equal? #f (member "g1@example.com" (inbox-ids)))
    (check-equal? '(4 7) (append (mail/store:count '("tag:unread")) (mail/store:count '("tag:unread") (mail/store:search-settings show-excluded))))
    (check-equal? '() (mail/store:search "id:g1@example.com"))
    (check-equal? '("personal-gmail/[Gmail]/All Mail" "personal-gmail/[Gmail]/Trash") (mail-test/maildir:message-folders "g1@example.com"))
    (check-equal? tags (tag-sets))))

(test "another tool's spam and deleted tags, and the user's own, stay through any index and search, and keep their messages hidden"
  (mail-test/maildir:notmuch "tag" "+spam" "--" "id:m6@example.net")
  (mail-test/maildir:add-message! "old-archive"
    (mail-test/maildir:simple-message "old1@example.org" "Old <old@example.org>" "jay@example.org" "Ancient" "Sun, 01 Nov 2026 09:00:00 +0000"))
  (mail-test/maildir:notmuch "new")
  (mail-test/maildir:notmuch "tag" "+deleted" "--" "id:old1@example.org")
  (mail/store:tag! "id:m7@example.net" '("+spam"))
  (mail/store:index!)
  (mail/store:search "*")
  (mail-test/maildir:notmuch "new" "--no-hooks")
  (check-equal? '("spam") (filter (lambda (t) (member t '("spam" "deleted"))) (mail-test/maildir:message-tags "m6@example.net")))
  (check-equal? '("deleted") (filter (lambda (t) (member t '("spam" "deleted"))) (mail-test/maildir:message-tags "old1@example.org")))
  (check-equal? '("spam") (filter (lambda (t) (member t '("spam" "deleted"))) (mail-test/maildir:message-tags "m7@example.net")))
  (check-equal? '() (mail/store:search "id:m6@example.net or id:old1@example.org or id:m7@example.net"))
  (check-equal? 3 (length (mail/store:search "id:m6@example.net or id:old1@example.org or id:m7@example.net"
                            (mail/store:search-settings show-excluded))))
  (mail-test/maildir:notmuch "tag" "-spam" "--" "id:m6@example.net" "or" "id:m7@example.net"))

(test "a folder deleted in another client, in a subfolder of the trash, is left out of searches and counts and listed by the trash search"
  (mail-test/maildir:add-message! "purelymail/Trash/Old Project"
    (mail-test/maildir:simple-message "op1@example.org" "Ola <ola@example.org>" "jay@example.org" "Project notes" "Tue, 08 Dec 2026 09:00:00 +0000"))
  (mail/store:index!)
  (let ([unread (car (mail/store:count '("tag:unread")))])
    (check-equal? '() (mail/store:search "subject:notes"))
    (check-equal? (list unread) (mail/store:count '("tag:unread")))
    (check (member "Project notes"
                   (subjects (mail/store:search (mail/store:role-query (mail/store:role trash)) (mail/store:search-settings show-excluded)))))))

(test "address completion offers whom the user wrote to, by prefix of address or name, most written to first, never spam's"
  (check-equal? '("Alice Example <alice@example.org>" "Carol Alder <carol@example.org>") (mail/store:addresses "al"))
  (check-equal? '("Dan <dan@example.net>") (mail/store:addresses "DAN"))
  (check-equal? '() (mail/store:addresses "vi")))
