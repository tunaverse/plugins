#!tuna
(import (tuna) (test) (test-runner) (tables) (mail store) (mail-test maildir))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)

(define (subjects threads) (map mail/store:thread-subject threads))

(define (inbox-ids)
  (list-sort string<?
    (apply append (map mail/store:thread-matched-ids (mail/store:search (mail/store:role-query (mail/store:role inbox)) 100 #f)))))

(define (file-in folder id)
  (find (lambda (f) (mail-test/maildir:contains? f (string-append "/" folder "/")))
        (mail-test/maildir:split-lines (mail-test/maildir:notmuch "search" "--output=files" "--exclude=false" (string-append "id:" id)))))

(define (move-elsewhere! id from to)
  (let ([path (file-in from id)])
    (mail-test/maildir:make-folder! to)
    (rename-file path (string-append (mail-test/maildir:mail-root) "/" to "/cur/" (path-last path) (if (mail-test/maildir:contains? path ":2,") "" ":2,")))))

(define (tag-sets) (mail-test/maildir:notmuch "dump" "--format=batch-tag"))

(test "a thread whose only matching message is in a trash or spam folder is left out, unless excluded mail is asked for"
  (check-equal? '() (mail/store:search "subject:receipt" 100 #f))
  (check-equal? '("Old receipt") (subjects (mail/store:search "subject:receipt" 100 #t)))
  (check-equal? '() (mail/store:search "subject:won" 100 #f))
  (let ([t (car (mail/store:search "from:gail" 100 #f))])
    (check-equal? 2 (mail/store:thread-matched t))
    (check-equal? 3 (mail/store:thread-total t))))

(test "a message tagged by the user's notmuch exclusion is left out too"
  (mail-test/maildir:notmuch "tag" "+deleted" "--" "id:m4@shop.example")
  (check-equal? '() (mail/store:search "id:m4@shop.example" 100 #f))
  (check-equal? '("Sale") (subjects (mail/store:search "id:m4@shop.example" 100 #t)))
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
    (check-equal? 4 (mail/store:count "tag:unread"))
    (check-equal? '() (mail/store:search "id:g1@example.com" 100 #f))
    (check-equal? '("personal-gmail/[Gmail]/All Mail" "personal-gmail/[Gmail]/Trash") (mail-test/maildir:message-folders "g1@example.com"))
    (check-equal? tags (tag-sets))))

(test "another tool's spam and deleted tags, and the user's own, stay through any index and search, and keep their messages hidden"
  (mail-test/maildir:notmuch "tag" "+spam" "--" "id:m6@example.net")
  (mail-test/maildir:add-message! "old-archive"
    (mail-test/maildir:simple-message "old1@example.org" "Old <old@example.org>" "jay@example.org" "Ancient" "Sun, 01 Nov 2026 09:00:00 +0000"))
  (mail-test/maildir:notmuch "new")
  (mail-test/maildir:notmuch "tag" "+deleted" "--" "id:old1@example.org")
  (mail/store:tag! '("m7@example.net") '("+spam"))
  (mail/store:index!)
  (mail/store:search "*" 100 #f)
  (mail-test/maildir:notmuch "new" "--no-hooks")
  (check-equal? '("spam") (filter (lambda (t) (member t '("spam" "deleted"))) (mail-test/maildir:message-tags "m6@example.net")))
  (check-equal? '("deleted") (filter (lambda (t) (member t '("spam" "deleted"))) (mail-test/maildir:message-tags "old1@example.org")))
  (check-equal? '("spam") (filter (lambda (t) (member t '("spam" "deleted"))) (mail-test/maildir:message-tags "m7@example.net")))
  (check-equal? '() (mail/store:search "id:m6@example.net or id:old1@example.org or id:m7@example.net" 100 #f))
  (check-equal? 3 (length (mail/store:search "id:m6@example.net or id:old1@example.org or id:m7@example.net" 100 #t)))
  (mail-test/maildir:notmuch "tag" "-spam" "--" "id:m6@example.net" "or" "id:m7@example.net"))

(test "a folder deleted in another client, in a subfolder of the trash, is left out of searches and counts and listed by the trash search"
  (mail-test/maildir:add-message! "purelymail/Trash/Old Project"
    (mail-test/maildir:simple-message "op1@example.org" "Ola <ola@example.org>" "jay@example.org" "Project notes" "Tue, 08 Dec 2026 09:00:00 +0000"))
  (mail/store:index!)
  (let ([unread (mail/store:count "tag:unread")])
    (check-equal? '() (mail/store:search "subject:notes" 100 #f))
    (check-equal? unread (mail/store:count "tag:unread"))
    (check (member "Project notes"
                   (subjects (mail/store:search (mail/store:role-query (mail/store:role trash)) 100 #t))))))

(test "addresses are those the user wrote to, the most written to first, then by name, never spam's, 5,000 at most"
  (mail-test/maildir:add-message! "purelymail/Sent"
    (mail-test/maildir:simple-message "dan2@example.org" "Jay B <jay@example.org>" "dan@example.net" "Again" "Tue, 08 Dec 2026 09:00:00 +0000"))
  (mail/store:index!)
  (check-equal?
    '("Alice Example <alice@example.org>" "Dan <dan@example.net>" "gail@example.com" "Carol Alder <carol@example.org>")
    (mail/store:addresses))
  (mail-test/maildir:add-message! "purelymail/Sent"
    (mail-test/maildir:simple-message "many@example.org" "Jay B <jay@example.org>"
      (format "~{a~a@many.example~^, ~}" (iota 5100)) "Many" "Tue, 08 Dec 2026 10:00:00 +0000"))
  (mail/store:index!)
  (let ([found (mail/store:addresses)])
    (check-equal? 5000 (length found))
    (check-equal? "Alice Example <alice@example.org>" (car found))))
