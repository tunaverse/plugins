(import (tuna) (test) (test-runner) (tables) (hooks) (options) (processes) (mail store) (mail-test maildir))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)

(define (raised-message thunk)
  (guard (c [(message-condition? c) (condition-message c)]) (thunk) 'no-raise))

(define changes '())
(define (note-change! query) (set! changes (cons query changes)))
(hooks:add! mail/store:changed note-change!)

(define (hook-file! name script)
  (let ([path (mail-test/maildir:home "Mail" ".notmuch" "hooks" name)])
    (mail-test/maildir:write-file! path (string-append "#!/bin/sh\n" script))
    (mail-test/maildir:run! "chmod" "+x" path)))

(define (no-hook! name) (mail-test/maildir:run! "rm" "-f" (mail-test/maildir:home "Mail" ".notmuch" "hooks" name)))

(define plain (tables:ref mail/store:accounts "purelymail"))
(define gmail (tables:ref mail/store:accounts "personal-gmail"))

(define (draft id)
  (string->utf8 (mail-test/maildir:simple-message id "Jay B <jay@example.org>" "alice@example.org" "Draft" "Tue, 08 Dec 2026 09:00:00 +0000")))

(test "a tag change applies to every message the query matches, and its flags reach the file's name"
  (set! changes '())
  (mail/store:tag! "id:m1@example.org" '("-unread" "+flagged"))
  (check-equal? '("flagged") (mail-test/maildir:message-tags "m1@example.org"))
  (check-equal? (string-append (mail-test/maildir:mail-root) "/purelymail/INBOX/cur/1796300001.1_1.lab,U=1:2,FS")
    (mail-test/maildir:notmuch-line "search" "--output=files" "id:m1@example.org"))
  (check-equal? '("id:m1@example.org") changes))

(test "a tag may hold a space, % or \""
  (mail/store:tag! "id:m1@example.org" '("+waiting on" "+50%" "+say \"hi\""))
  (check-equal? '("50%" "flagged" "say \"hi\"" "waiting on") (mail-test/maildir:message-tags "m1@example.org")))

(test "a change that is not +tag or -tag raises before notmuch runs"
  (check-equal? "not a tag change: inbox" (raised-message (lambda () (mail/store:tag! "id:m1@example.org" '("inbox")))))
  (check-equal? "not a tag change: +" (raised-message (lambda () (mail/store:tag! "id:m1@example.org" '("+")))))
  (check-equal? '("50%" "flagged" "say \"hi\"" "waiting on") (mail-test/maildir:message-tags "m1@example.org")))

(test "an entry of before-tag that raises stops the change, and the raise reaches the caller"
  (let ([refuse (lambda (query changes) (error 'test "refused"))] [seen #f])
    (hooks:add! mail/store:before-tag (lambda (query changes) (set! seen (list query changes))))
    (hooks:add! mail/store:before-tag refuse)
    (check-equal? "refused" (raised-message (lambda () (mail/store:tag! "id:m1@example.org" '("+blocked")))))
    (hooks:remove! mail/store:before-tag refuse)
    (check-equal? '("id:m1@example.org" ("+blocked")) seen)
    (check-equal? #f (member "blocked" (mail-test/maildir:message-tags "m1@example.org")))))

(test "a before-tag entry may itself change tags, and later changes still run"
  (let ([entry (lambda (query changes)
                 (unless (equal? query "id:m4@shop.example")
                   (mail/store:tag! "id:m4@shop.example" '("+seen-by-hook"))))]
        [done #f])
    (hooks:add! mail/store:before-tag entry)
    (spawn-task (lambda (restore) (mail/store:tag! "id:m1@example.org" '("+outer")) (set! done #t)))
    (test-runner:wait-until (lambda () done))
    (hooks:remove! mail/store:before-tag entry)
    (check (member "outer" (mail-test/maildir:message-tags "m1@example.org")))
    (check (member "seen-by-hook" (mail-test/maildir:message-tags "m4@shop.example")))
    (mail/store:tag! "id:m1@example.org" '("-outer"))))

(test "an insert writes the message into its account's folder, indexed with its tags, and returns its Message-ID"
  (set! changes '())
  (let ([id (mail/store:insert! plain (mail/store:role sent)
              (string->utf8 (mail-test/maildir:simple-message "sent1@example.org" "Jay B <jay@example.org>" "alice@example.org"
                              "Sent copy" "Tue, 08 Dec 2026 09:00:00 +0000"))
              '("+sent" "-unread"))])
    (check-equal? "sent1@example.org" id)
    (check-equal? '("sent") (mail-test/maildir:message-tags id))
    (check (exists (lambda (f) (and (mail-test/maildir:contains? f "cur/") (mail-test/maildir:contains? f ":2,S")))
                   (mail-test/maildir:folder-files "purelymail/Sent")))
    (check-equal? '(#f) changes)))

(test "an insert into a role the server keeps, a folder that does not exist, or without a Message-ID raises"
  (check-equal? "personal-gmail's server files its own sent mail"
    (raised-message (lambda () (mail/store:insert! gmail (mail/store:role sent) (draft "x1@example.org") '()))))
  (check-equal? "notmuch insert reads a tag starting with - as an option: --folder=elsewhere"
    (raised-message (lambda () (mail/store:insert! plain (mail/store:role drafts) (draft "x3@example.org") '("--folder=elsewhere")))))
  (check-equal? "a message to insert needs a Message-ID"
    (raised-message (lambda () (mail/store:insert! plain (mail/store:role drafts) (string->utf8 "From: a@b.org\n\nno id\n") '()))))
  (let ([missing (mail/store:account [maildir "purelymail"] [addresses "jay@example.org"] [folders [drafts "NoSuch"]])])
    (let ([message (raised-message (lambda () (mail/store:insert! missing (mail/store:role drafts) (draft "x2@example.org") '())))])
      (check (mail-test/maildir:contains? message "Error: open '"))
      (check (mail-test/maildir:contains? message "No such file or directory")))))

(test "an index adds what arrived, runs notmuch's hooks, writes no tag, and tells mail/store:changed"
  (set! changes '())
  (hook-file! "pre-new" (format "touch ~a\n" (mail-test/maildir:home "pre-new-ran")))
  (do ([i 0 (fx+ i 1)]) ((fx= i 9))
    (mail-test/maildir:add-message! "purelymail/INBOX"
      (mail-test/maildir:simple-message (format "bulk~a@example.org" i) "Bulk <bulk@example.org>" "jay@example.org" "Bulk"
        "Tue, 08 Dec 2026 10:00:00 +0000")))
  (check-equal? 9 (mail/store:index!))
  (check (file-exists? (mail-test/maildir:home "pre-new-ran")))
  (check-equal? '("unread") (mail-test/maildir:message-tags "bulk0@example.org"))
  (check-equal? 0 (mail/store:index!))
  (check-equal? '(#f #f) changes)
  (no-hook! "pre-new"))

(test "an index whose pre-new hook fails raises and indexes nothing"
  (hook-file! "pre-new" "echo 'no item found' >&2\nexit 1\n")
  (mail-test/maildir:add-message! "purelymail/INBOX"
    (mail-test/maildir:simple-message "late@example.org" "Late <late@example.org>" "jay@example.org" "Late" "Tue, 08 Dec 2026 11:00:00 +0000"))
  (check-equal? "no item found" (guard (c [(mail/store:failed-condition? c) (condition-message c)]) (mail/store:index!)))
  (check-equal? "0\n" (mail-test/maildir:notmuch "count" "id:late@example.org"))
  (no-hook! "pre-new")
  (check-equal? 1 (mail/store:index!)))

(test "a change waits for the changes called before it"
  (let ([order '()] [gate (mail-test/maildir:home "gate")])
    (hook-file! "pre-new" (format "while [ ! -e ~a ]; do sleep 0.01; done\n" gate))
    (let* ([note (lambda (query) (set! order (cons query order)))]
           [indexing (spawn-task (lambda (restore) (mail/store:index!)))])
      (hooks:add! mail/store:changed note)
      (test-runner:wait-until (lambda () (exists (lambda (p) (equal? (processes:command-line p) '("notmuch" "new"))) (processes:all))))
      (let ([tagging (spawn-task (lambda (restore) (mail/store:tag! "id:m3@example.se" '("+queued"))))])
        (test-runner:wait-for-batch)
        (check-equal? #f (member "queued" (mail-test/maildir:message-tags "m3@example.se")))
        (mail-test/maildir:write-file! gate "")
        (join-task indexing)
        (join-task tagging)
        (hooks:remove! mail/store:changed note)
        (check-equal? '(#f "id:m3@example.se") (reverse order))
        (check (member "queued" (mail-test/maildir:message-tags "m3@example.se")))))
    (no-hook! "pre-new")))

(test "a change made while another program's notmuch new holds the database waits for it, then succeeds"
  (do ([i 0 (fx+ i 1)]) ((fx= i 300))
    (mail-test/maildir:add-message! "purelymail/Archive"
      (mail-test/maildir:simple-message (format "busy~a@example.org" i) "Busy <busy@example.org>" "jay@example.org" "Busy"
        "Tue, 08 Dec 2026 12:00:00 +0000")))
  (let* ([ended #f]
         [other (processes:start "notmuch" '("new") (lambda (bytes end) (void)) (lambda (status) (set! ended status)))])
    (mail/store:tag! "id:m3@example.se" '("+while-busy"))
    (test-runner:wait-until (lambda () ended))
    (check-equal? 0 ended)
    (check (member "while-busy" (mail-test/maildir:message-tags "m3@example.se")))))

(test "a draft leaves the drafts folder by its id, keeping its other files; a server or removing role raises"
  (set! changes '())
  (mail/store:remove-from-folder! "g3@gmail.com" (mail/store:role drafts))
  (check-equal? '("personal-gmail/[Gmail]/All Mail") (mail-test/maildir:message-folders "g3@gmail.com"))
  (check-equal? '(#f) changes)
  (check-equal? "personal-gmail's server files its own sent mail"
    (raised-message (lambda () (mail/store:remove-from-folder! "g3@gmail.com" (mail/store:role sent)))))
  (check-equal? "personal-gmail archives by removing mail from its inbox, so it has no archive folder"
    (raised-message (lambda () (mail/store:remove-from-folder! "g3@gmail.com" (mail/store:role archive))))))

(test "a draft leaves the drafts folder when mbsync renamed its file since the last index"
  (let ([text (mail-test/maildir:simple-message "g7@gmail.com" "Jay B <me@gmail.com>" "gail@example.com" "Second draft"
                "Wed, 09 Dec 2026 09:00:00 +0000")])
    (let ([draft (mail-test/maildir:add-message! "personal-gmail/[Gmail]/Drafts" text "DS")])
      (mail-test/maildir:add-message! "personal-gmail/[Gmail]/All Mail" text "DS")
      (mail-test/maildir:notmuch "new")
      (rename-file draft (string-append (path-parent draft) "/renamed-" (path-last draft)))))
  (mail/store:remove-from-folder! "g7@gmail.com" (mail/store:role drafts))
  (check-equal? '("personal-gmail/[Gmail]/All Mail") (mail-test/maildir:message-folders "g7@gmail.com")))
