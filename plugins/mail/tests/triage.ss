#!tuna
(import (tuna) (test) (test-runner) (hooks) (mail store) (mail-test maildir))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(mail-test/maildir:hear!)

(define (ids . queries) (apply mail-test/maildir:thread-ids queries))

(define (folders id) (mail-test/maildir:message-folders id))

(define (tags id) (mail-test/maildir:message-tags id))

(define (file-in folder id) (mail-test/maildir:file-in folder id))

(define (said) (mail-test/maildir:last-said))

(define (modified path) (time-second (file-modification-time path)))

(define (arrive! folder id subject . more)
  (mail-test/maildir:add-message! folder
    (apply mail-test/maildir:simple-message id "Ann <ann@example.net>" "jay@example.org" subject "Tue, 08 Dec 2026 09:00:00 +0000" more)))

(define (reply-to id) (cons "In-Reply-To" (format "<~a>" id)))

(test "archive moves each inbox file to the archive folder, dropping mbsync's UID and keeping flags and time, and changes no tag"
  (let ([before (file-in "purelymail/INBOX" "m3@example.se")] [tags-before (tags "m3@example.se")])
    (mail-test/maildir:run! "touch" "-t" "202611010900" before)
    (let ([time-before (modified before)])
      (check-equal? 1 (mail/store:archive (ids "id:m3@example.se") "1 thread"))
      (check-equal? '("purelymail/Archive") (folders "m3@example.se"))
      (let ([after (file-in "purelymail/Archive" "m3@example.se")])
        (check-equal? "1796300003.3_1.lab:2,FS" (path-last after))
        (check-equal? time-before (modified after)))
      (check-equal? tags-before (tags "m3@example.se"))
      (check-equal? "Archived 1 thread" (said)))))

(test "archive of a message that came twice moves both its files"
  (arrive! "purelymail/INBOX" "twice@x" "Twice")
  (arrive! "purelymail/INBOX" "twice@x" "Twice")
  (mail/store:index!)
  (check-equal? 1 (mail/store:archive '("twice@x") "1 thread"))
  (check-equal? '("purelymail/Archive" "purelymail/Archive") (folders "twice@x"))
  (check-equal? '("twice@x") (mail/store:undo))
  (check-equal? '("purelymail/INBOX" "purelymail/INBOX") (folders "twice@x")))

(test "a file whose name is taken in the folder it goes to replaces nothing"
  (arrive! "purelymail/INBOX" "taken@x" "Taken")
  (mail/store:index!)
  (let* ([path (file-in "purelymail/INBOX" "taken@x")] [unique (path-last path)]
         [cut (let loop ([i 0]) (if (char=? (string-ref unique i) #\,) i (loop (fx+ i 1))))]
         [other (string-append (mail-test/maildir:mail-root) "/purelymail/Archive/cur/" (substring unique 0 cut) ":2,")])
    (mail-test/maildir:write-file! other "From: other@example.net\nMessage-ID: <other@x>\n\nkept\n")
    (check-equal? 1 (mail/store:archive '("taken@x") "1 thread"))
    (check-equal? '("purelymail/Archive") (folders "taken@x"))
    (check-equal? '("purelymail/Archive") (folders "other@x"))
    (delete-file other)))

(test "archive leaves a message with no inbox file where it is"
  (mail/store:archive (ids "id:m1@example.org") "1 thread")
  (check-equal? '("purelymail/Archive") (folders "m1@example.org"))
  (check-equal? '("purelymail/Sent") (folders "m2@example.org")))

(define (undoes-nothing? thunk)
  (mail/store:toggle-flag '("m6@example.net") "1 thread")
  (thunk)
  (let ([text (said)])
    (mail/store:undo)
    (check-equal? "Undid star of 1 thread" (said))
    text))

(test "an act that moves nothing says so, returns 0 and leaves nothing to undo"
  (let ([nothing (lambda (thunk) (undoes-nothing? (lambda () (check-equal? 0 (thunk)))))])
    (check-equal? "Nothing to archive" (nothing (lambda () (mail/store:archive '("m1@example.org") "1 thread"))))
    (check-equal? "Nothing to delete" (nothing (lambda () (mail/store:delete '("m8@example.org") "1 thread"))))
    (check-equal? "Nothing to mark spam" (nothing (lambda () (mail/store:spam '("m2@example.org") "1 thread"))))
    (check-equal? "Already in the inbox" (nothing (lambda () (mail/store:to-inbox '("m4@shop.example") "1 thread" #f))))
    (check-equal? "Nothing to move to the inbox" (nothing (lambda () (mail/store:to-inbox '("m2@example.org") "1 thread" #t))))
    (check-equal? "Already tagged so" (nothing (lambda () (mail/store:add-tags '("m4@shop.example") "1 thread" '("unread")))))
    (check-equal? "Not tagged so" (nothing (lambda () (mail/store:remove-tags '("m4@shop.example") "1 thread" '("work")))))))

(test "delete moves each message to the trash, where searches leave it out, and a draft too"
  (mail-test/maildir:add-message! "purelymail/Drafts"
    (mail-test/maildir:simple-message "d1@example.org" "Jay B <jay@example.org>" "bob@example.org" "Unsent" "Tue, 08 Dec 2026 09:00:00 +0000") "DS")
  (mail/store:index!)
  (check-equal? 2 (mail/store:delete (ids "id:m4@shop.example" "id:d1@example.org") "2 threads"))
  (check-equal? '("purelymail/Trash") (folders "m4@shop.example"))
  (check-equal? '("purelymail/Trash") (folders "d1@example.org"))
  (check-equal? '() (mail/store:search "id:m4@shop.example" 100 #f))
  (check-equal? #f (member "deleted" (tags "m4@shop.example")))
  (check-equal? "Deleted 2 threads" (said))
  (mail/store:undo)
  (check-equal? '("purelymail/Drafts") (folders "d1@example.org"))
  (check-equal? '("purelymail/INBOX") (folders "m4@shop.example")))

(test "delete and spam leave a message that is in the trash or spam already, with its other copies, where it is"
  (arrive! "purelymail/Trash" "both@x" "Both")
  (arrive! "purelymail/Archive" "both@x" "Both")
  (mail/store:index!)
  (check-equal? 0 (mail/store:delete '("both@x") "1 thread"))
  (check-equal? 0 (mail/store:spam '("both@x" "s1@scam.biz") "2 threads"))
  (check-equal? '("purelymail/Archive" "purelymail/Trash") (folders "both@x")))

(test "spam moves the messages not from the user to the spam folder and leaves the user's own"
  (check-equal? 1 (mail/store:to-inbox (ids "id:m1@example.org") "1 thread" #f))
  (check-equal? 1 (mail/store:spam (ids "id:m1@example.org") "1 thread"))
  (check-equal? '("purelymail/Junk") (folders "m1@example.org"))
  (check-equal? '("purelymail/Sent") (folders "m2@example.org"))
  (check-equal? #f (member "spam" (tags "m1@example.org")))
  (check-equal? "Marked 1 thread spam" (said)))

(test "mail comes back to the inbox from the archive, and from the spam and trash for who sees those"
  (check-equal? 0 (mail/store:to-inbox (ids "id:m1@example.org") "1 thread" #f))
  (check-equal? '("purelymail/Junk") (folders "m1@example.org"))
  (check-equal? 1 (mail/store:to-inbox (ids "id:m1@example.org") "1 thread" #t))
  (check-equal? '("purelymail/INBOX") (folders "m1@example.org"))
  (check-equal? "Moved 1 thread to the inbox" (said))
  (mail/store:delete '("m4@shop.example") "1 thread")
  (check-equal? 1 (mail/store:to-inbox '("m4@shop.example") "1 thread" #t))
  (check-equal? '("purelymail/INBOX") (folders "m4@shop.example"))
  (check-equal? 1 (mail/store:to-inbox '("m3@example.se") "1 thread" #f))
  (check-equal? '("purelymail/INBOX") (folders "m3@example.se")))

(test "an archived thread that holds a spam and a deleted message comes back without them"
  (arrive! "purelymail/Archive" "t1@x" "Talk")
  (arrive! "purelymail/Junk" "t2@x" "Re: Talk" (reply-to "t1@x"))
  (arrive! "purelymail/Trash" "t3@x" "Re: Talk" (reply-to "t1@x"))
  (mail/store:index!)
  (let ([row (car (mail/store:search "id:t1@x" 1 #f))])
    (check-equal? '("t1@x" "t2@x" "t3@x") (list-sort string<? (mail/store:thread-ids row)))
    (check-equal? 1 (mail/store:to-inbox (mail/store:thread-ids row) "1 thread" #f))
    (check-equal? '(("purelymail/INBOX") ("purelymail/Junk") ("purelymail/Trash")) (map folders '("t1@x" "t2@x" "t3@x")))))

(test "a read mark is taken from every message when any is unread, else every message gets it, and the files' flags follow"
  (check-equal? '(("unread") ()) (map tags '("m1@example.org" "m2@example.org")))
  (check-equal? 1 (mail/store:toggle-unread (ids "id:m1@example.org") "1 thread"))
  (check-equal? '(() ()) (map tags '("m1@example.org" "m2@example.org")))
  (check (mail-test/maildir:contains? (path-last (file-in "purelymail/INBOX" "m1@example.org")) ":2,S"))
  (check-equal? "Marked 1 thread read" (said))
  (check-equal? 2 (mail/store:toggle-unread (ids "id:m1@example.org") "1 thread"))
  (check-equal? '(("unread") ("unread")) (map tags '("m1@example.org" "m2@example.org")))
  (check (not (mail-test/maildir:contains? (path-last (file-in "purelymail/Sent" "m2@example.org")) "S")))
  (check-equal? "Marked 1 thread unread" (said)))

(test "a star is taken from every message when any has one, else every message gets one"
  (mail/store:tag! '("m2@example.org") '("+flagged"))
  (check-equal? 1 (mail/store:toggle-flag (ids "id:m1@example.org") "1 thread"))
  (check-equal? #f (exists (lambda (id) (member "flagged" (tags id))) '("m1@example.org" "m2@example.org")))
  (check-equal? "Unstarred 1 thread" (said))
  (check-equal? 2 (mail/store:toggle-flag (ids "id:m1@example.org") "1 thread"))
  (check (for-all (lambda (id) (member "flagged" (tags id))) '("m1@example.org" "m2@example.org")))
  (check-equal? "Starred 1 thread" (said))
  (mail/store:undo))

(test "a mark made after mbsync renamed a file of the message stands after the next index"
  (mail-test/maildir:set-flags! (file-in "purelymail/INBOX" "m6@example.net") "RS")
  (mail/store:toggle-unread '("m6@example.net") "1 thread")
  (mail/store:index!)
  (check-equal? '("replied" "unread") (tags "m6@example.net"))
  (mail/store:undo))

(test "tags are added to and taken from every message, and what is said shows them as typed, without what would reorder it"
  (mail/store:tag! '("m1@example.org" "m2@example.org") '("-unread"))
  (check-equal? 2 (mail/store:add-tags (ids "id:m1@example.org") "1 thread" '("work" "50~%\x202e;")))
  (check-equal? '("50~%\x202e;" "work") (tags "m1@example.org"))
  (check-equal? "Tagged 1 thread +work +50~%" (said))
  (check-equal? 2 (mail/store:remove-tags (ids "id:m1@example.org") "1 thread" '("50~%\x202e;")))
  (check-equal? '("work") (tags "m2@example.org"))
  (check-equal? "Untagged 1 thread -50~%" (said)))

(test "a tag notmuch refuses says why and changes nothing"
  (check-equal? #f (mail/store:add-tags (ids "id:m1@example.org") "1 thread" '("fine" "-x")))
  (check (mail-test/maildir:contains? (said) "Could not tag: "))
  (check-equal? '("work") (tags "m1@example.org")))

(test "a message that arrived in the thread after its row was drawn keeps its file and tags"
  (let ([known (ids "id:m1@example.org")])
    (arrive! "purelymail/INBOX" "m11@example.org" "Re: Lunch?" (reply-to "m2@example.org") (cons "References" "<m1@example.org> <m2@example.org>"))
    (mail/store:index!)
    (mail/store:archive known "1 thread")
    (mail/store:toggle-flag known "1 thread")
    (check-equal? '("purelymail/INBOX") (folders "m11@example.org"))
    (check-equal? '("unread") (tags "m11@example.org"))
    (check-equal? '("purelymail/Archive") (folders "m1@example.org"))))

(test "a message that is gone says so, and the rest of a step goes on"
  (arrive! "purelymail/INBOX" "gone@x" "Gone")
  (mail/store:index!)
  (delete-file (file-in "purelymail/INBOX" "gone@x") #t)
  (check-equal? 0 (mail/store:delete '("gone@x") "1 message"))
  (check-equal? "This message is no longer here" (said))
  (check-equal? 0 (mail/store:delete '("gone@x" "never@x") "2 threads"))
  (check-equal? "None of the 2 threads is here any longer" (said))
  (check-equal? 1 (mail/store:archive '("gone@x" "m5@example.net") "2 threads"))
  (check-equal? '("purelymail/Archive") (folders "m5@example.net")))

(test "after a step, changed is called once, and no hook of notmuch's ran"
  (let ([changes 0] [marker (mail-test/maildir:home "hook-ran")])
    (define (note-change) (set! changes (fx+ changes 1)))
    (mail-test/maildir:write-file! (mail-test/maildir:home "Mail" ".notmuch" "hooks" "pre-new") (format "#!/bin/sh\ntouch ~a\n" marker))
    (mail-test/maildir:run! "chmod" "+x" (mail-test/maildir:home "Mail" ".notmuch" "hooks" "pre-new"))
    (hooks:add! mail/store:changed note-change)
    (mail/store:archive '("m7@example.net") "1 thread")
    (hooks:remove! mail/store:changed note-change)
    (check-equal? 1 changes)
    (check-equal? #f (file-exists? marker))))
