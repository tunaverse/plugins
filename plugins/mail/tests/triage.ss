(import (tuna) (test) (test-runner) (tables) (hooks) (options) (buffers) (ask) (mail store) (mail-test maildir))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(mail-test/maildir:hear!)

(define list-buffer (mail-test/maildir:list-buffer))

(define (thread query) (mail-test/maildir:thread-of query))

(define (at! . queries) (mail-test/maildir:point-at! (map thread queries)))

(define (folders id) (mail-test/maildir:message-folders id))

(define (tags id) (mail-test/maildir:message-tags id))

(define (file-in folder id)
  (find (lambda (f) (mail-test/maildir:contains? f (string-append "/" folder "/")))
        (mail-test/maildir:split-lines (mail-test/maildir:notmuch "search" "--output=files" "--exclude=false" (string-append "id:" id)))))

(define (modified path) (time-second (file-modification-time path)))

(define (raised-message thunk)
  (guard (c [(message-condition? c) (condition-message c)]) (thunk) 'no-raise))

(test "archive moves each inbox file to the archive folder, dropping mbsync's UID and keeping flags and time, and changes no tag"
  (at! "id:m3@example.se")
  (let ([before (file-in "purelymail/INBOX" "m3@example.se")] [tags-before (tags "m3@example.se")])
    (mail-test/maildir:run! "touch" "-t" "202611010900" before)
    (let ([time-before (modified before)])
      (mail/store:archive list-buffer)
      (check-equal? '("purelymail/Archive") (folders "m3@example.se"))
      (let ([after (file-in "purelymail/Archive" "m3@example.se")])
        (check-equal? "1796300003.3_1.lab:2,FS" (path-last after))
        (check-equal? time-before (modified after)))
      (check-equal? tags-before (tags "m3@example.se"))
      (check-equal? "Archived 1 thread" (mail-test/maildir:last-said)))))

(test "archive leaves a message with no inbox file where it is"
  (at! "id:m1@example.org")
  (mail/store:archive list-buffer)
  (check-equal? '("purelymail/Archive") (folders "m1@example.org"))
  (check-equal? '("purelymail/Sent") (folders "m2@example.org")))

(test "delete moves each primary file to the trash, where searches leave it out; a draft only in drafts stays"
  (mail-test/maildir:add-message! "purelymail/Drafts"
    (mail-test/maildir:simple-message "d1@example.org" "Jay B <jay@example.org>" "bob@example.org" "Unsent" "Tue, 08 Dec 2026 09:00:00 +0000") "DS")
  (mail/store:index!)
  (at! "id:m4@shop.example" "id:d1@example.org")
  (mail/store:delete list-buffer)
  (check-equal? '("purelymail/Trash") (folders "m4@shop.example"))
  (check-equal? '("purelymail/Drafts") (folders "d1@example.org"))
  (check-equal? '() (mail/store:search "id:m4@shop.example"))
  (check-equal? #f (member "deleted" (tags "m4@shop.example")))
  (check-equal? "Deleted 2 threads" (mail-test/maildir:last-said)))

(test "spam moves the messages not from the user to the spam folder and leaves the user's own"
  (at! "id:m2@example.org")
  (mail/store:unarchive list-buffer)
  (let ([lunch (thread "id:m1@example.org")])
    (mail-test/maildir:point-at! (list lunch))
    (mail/store:spam list-buffer)
    (check-equal? '("purelymail/Junk") (folders "m1@example.org"))
    (check-equal? '("purelymail/Sent") (folders "m2@example.org"))
    (check-equal? #f (member "spam" (tags "m1@example.org")))
    (check-equal? "Marked 1 thread spam" (mail-test/maildir:last-said))))

(test "unarchive, undelete and unspam move their threads back to the inbox"
  (at! "id:m1@example.org")
  (mail/store:unspam list-buffer)
  (check-equal? '("purelymail/INBOX") (folders "m1@example.org"))
  (check-equal? "Moved 1 thread to the inbox" (mail-test/maildir:last-said))
  (at! "id:m4@shop.example")
  (mail/store:undelete list-buffer)
  (check-equal? '("purelymail/INBOX") (folders "m4@shop.example"))
  (at! "id:m3@example.se")
  (mail/store:unarchive list-buffer)
  (check-equal? '("purelymail/INBOX") (folders "m3@example.se")))

(test "u marks every message unread when any is read, else read, and the files' flags follow"
  (at! "id:m1@example.org")
  (mail/store:toggle-unread list-buffer)
  (check-equal? '("unread") (tags "m2@example.org"))
  (check (not (mail-test/maildir:contains? (path-last (file-in "purelymail/Sent" "m2@example.org")) "S")))
  (check-equal? "Marked 1 thread unread" (mail-test/maildir:last-said))
  (mail/store:toggle-unread list-buffer)
  (check-equal? '() (tags "m1@example.org"))
  (check-equal? '() (tags "m2@example.org"))
  (check (mail-test/maildir:contains? (path-last (file-in "purelymail/INBOX" "m1@example.org")) ":2,S"))
  (check-equal? "Marked 1 thread read" (mail-test/maildir:last-said)))

(test "* flags every message when any is unflagged, else unflags them"
  (at! "id:m1@example.org")
  (mail/store:toggle-flag list-buffer)
  (check-equal? '("flagged") (tags "m1@example.org"))
  (check-equal? "Flagged 1 thread" (mail-test/maildir:last-said))
  (mail/store:toggle-flag list-buffer)
  (check-equal? '() (tags "m1@example.org"))
  (check-equal? "Unflagged 1 thread" (mail-test/maildir:last-said)))

(test "adding tags adds each to every message of the threads"
  (at! "id:m1@example.org")
  (mail/store:add-tags list-buffer '("work" "later"))
  (check-equal? '("later" "work") (tags "m1@example.org"))
  (check-equal? "Tagged 1 thread +work +later" (mail-test/maildir:last-said)))

(test "removing tags removes each from every message of the threads"
  (at! "id:m1@example.org")
  (mail/store:remove-tags list-buffer '("work"))
  (check-equal? '("later") (tags "m1@example.org"))
  (check-equal? "Untagged 1 thread -work" (mail-test/maildir:last-said)))

(test "a region's threads are acted on together, however many, without asking"
  (at! "id:m1@example.org" "id:m4@shop.example" "id:m5@example.net")
  (mail/store:archive list-buffer)
  (check-equal? "Archived 3 threads" (mail-test/maildir:last-said))
  (check-equal? '("purelymail/Archive") (folders "m5@example.net"))
  (mail/store:unarchive list-buffer))

(test "with no thread at point a triage command raises and changes nothing"
  (mail-test/maildir:point-at! '())
  (check-equal? "No thread here" (raised-message (lambda () (mail/store:archive list-buffer))))
  (check-equal? "No thread here" (raised-message (lambda () (mail/store:toggle-unread list-buffer)))))

(test "a message that arrived in the thread after its row was drawn keeps its file and tags"
  (let ([lunch (thread "id:m1@example.org")])
    (mail-test/maildir:add-message! "purelymail/INBOX"
      (mail-test/maildir:simple-message "m11@example.org" "Alice Example <alice@example.org>" "jay@example.org" "Re: Lunch?"
        "Tue, 08 Dec 2026 09:00:00 +0000" (cons "In-Reply-To" "<m2@example.org>") (cons "References" "<m1@example.org> <m2@example.org>")))
    (mail/store:index!)
    (mail-test/maildir:point-at! (list lunch))
    (mail/store:archive list-buffer)
    (mail/store:toggle-flag list-buffer)
    (check-equal? '("purelymail/INBOX") (folders "m11@example.org"))
    (check-equal? '("unread") (tags "m11@example.org"))
    (check-equal? '("purelymail/Archive") (folders "m1@example.org"))))

(test "after a step, changed is called once with the stable query, triaged with the buffer, threads and command, and no hook ran"
  (let ([changes '()] [triaged '()] [marker (mail-test/maildir:home "hook-ran")])
    (mail-test/maildir:write-file! (mail-test/maildir:home "Mail" ".notmuch" "hooks" "pre-new") (format "#!/bin/sh\ntouch ~a\n" marker))
    (mail-test/maildir:run! "chmod" "+x" (mail-test/maildir:home "Mail" ".notmuch" "hooks" "pre-new"))
    (let ([t (thread "id:m7@example.net")]
          [note-change (lambda (q) (set! changes (cons q changes)))]
          [note-triage (lambda (b ts c) (set! triaged (list b ts c)))])
      (mail-test/maildir:point-at! (list t))
      (hooks:add! mail/store:changed note-change)
      (hooks:add! mail/store:triaged note-triage)
      (mail/store:archive list-buffer)
      (hooks:remove! mail/store:changed note-change)
      (hooks:remove! mail/store:triaged note-triage)
      (check-equal? (list (mail/store:thread-query t)) changes)
      (check-equal? "id:m7@example.net" (mail/store:thread-query t))
      (check (and (eq? list-buffer (car triaged)) (equal? (list t) (cadr triaged)) (eq? mail/store:archive (caddr triaged))))
      (check-equal? #f (file-exists? marker)))))
