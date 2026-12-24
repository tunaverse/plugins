#!tuna
(import (tuna) (test) (test-runner) (tables) (options) (mail store) (mail-test maildir))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(mail-test/maildir:hear!)

(define (folders id) (mail-test/maildir:message-folders id))

(define (tags id) (mail-test/maildir:message-tags id))

(define (file-in folder id) (mail-test/maildir:file-in folder id))

(define (said) (mail-test/maildir:last-said))

(define (archive! . ids)
  (mail/store:archive ids (if (null? (cdr ids)) "1 thread" (format "~a threads" (length ids)))))

(define (together! . thunks)
  (let ([tasks (fold-left (lambda (tasks thunk) (cons (spawn-task (lambda (restore) (thunk))) tasks)) '() thunks)])
    (for-each (lambda (task) (let-values ([(how detail) (join-task task)]) (check-equal? 'returned how))) tasks)))

(define (forget-steps!) (unless (null? (mail/store:undo)) (forget-steps!)))

(define (stub-notmuch! script)
  (let ([path (mail-test/maildir:home "bin" "notmuch-stub")])
    (mail-test/maildir:write-file! path (string-append "#!/bin/sh\n" script "\nexec notmuch \"$@\"\n"))
    (mail-test/maildir:run! "chmod" "+x" path)
    (options:set! mail/store:notmuch-program path)))

(test "with nothing done, undo says so"
  (check-equal? '() (mail/store:undo))
  (check-equal? "No further mail undo information" (said)))

(test "undo of an archive brings each file still in the archive back, and keeps what a sync changed since"
  (archive! "m3@example.se")
  (mail-test/maildir:set-flags! (file-in "purelymail/Archive" "m3@example.se") "FRS")
  (check-equal? '("m3@example.se") (mail/store:undo))
  (check-equal? '("purelymail/INBOX") (folders "m3@example.se"))
  (check-equal? '("flagged" "replied") (tags "m3@example.se"))
  (check-equal? "Undid archive of 1 thread" (said)))

(test "undo gives back only the tags the step changed, keeping a change made since"
  (mail/store:toggle-unread '("m4@shop.example") "1 thread")
  (check-equal? '() (tags "m4@shop.example"))
  (mail/store:tag! '("m4@shop.example") '("+flagged"))
  (mail/store:undo)
  (check-equal? '("flagged" "unread") (tags "m4@shop.example"))
  (check-equal? "Undid mark read of 1 thread" (said))
  (mail/store:tag! '("m4@shop.example") '("-flagged")))

(test "undo leaves messages that had moved since, or have gone, and says how many, and brings the others back"
  (archive! "m4@shop.example" "m5@example.net" "m6@example.net")
  (mail-test/maildir:move-to! (file-in "purelymail/Archive" "m4@shop.example") "purelymail/Receipts")
  (delete-file (file-in "purelymail/Archive" "m6@example.net") #t)
  (mail/store:undo)
  (check-equal? '("purelymail/Receipts") (folders "m4@shop.example"))
  (check-equal? '("purelymail/INBOX") (folders "m5@example.net"))
  (check-equal? "Undid archive of 3 threads; 2 messages had moved since" (said)))

(test "undo takes back one step a call, the newest first, then says that there is none"
  (mail/store:toggle-flag '("m5@example.net") "1 thread")
  (archive! "m5@example.net")
  (mail/store:undo)
  (check-equal? '("purelymail/INBOX") (folders "m5@example.net"))
  (check-equal? '("attachment" "flagged" "unread") (tags "m5@example.net"))
  (mail/store:undo)
  (check-equal? '("attachment" "unread") (tags "m5@example.net"))
  (check-equal? '() (mail/store:undo)))

(test "two undos at once take back two steps, in order"
  (archive! "m5@example.net")
  (archive! "m7@example.net")
  (mail-test/maildir:forget-said!)
  (together! mail/store:undo mail/store:undo)
  (check-equal? '(("purelymail/INBOX") ("purelymail/INBOX")) (map folders '("m5@example.net" "m7@example.net")))
  (check-equal? '("Undid archive of 1 thread" "Undid archive of 1 thread") (mail-test/maildir:said)))

(test "an undo asked for while a step runs takes that step back, and the one before stays to undo"
  (archive! "m5@example.net")
  (together! (lambda () (archive! "m7@example.net")) mail/store:undo)
  (check-equal? '(("purelymail/Archive") ("purelymail/INBOX")) (map folders '("m5@example.net" "m7@example.net")))
  (mail/store:undo)
  (check-equal? '("purelymail/INBOX") (folders "m5@example.net")))

(test "steps called together run in order, and one after a step that fails still runs"
  (mail-test/maildir:forget-said!)
  (mail-test/maildir:run! "chmod" "555" (string-append (mail-test/maildir:mail-root) "/purelymail/Junk/cur"))
  (together! (lambda () (archive! "m1@example.org")) (lambda () (mail/store:spam '("m5@example.net") "1 thread"))
             (lambda () (mail/store:delete '("m7@example.net") "1 thread")))
  (mail-test/maildir:run! "chmod" "755" (string-append (mail-test/maildir:mail-root) "/purelymail/Junk/cur"))
  (let ([said (mail-test/maildir:said)])
    (check-equal? '("Archived 1 thread" "Deleted 1 thread") (list (car said) (caddr said)))
    (check (mail-test/maildir:contains? (cadr said) "Could not mark spam: "))
    (check (mail-test/maildir:contains? (cadr said) "ermission denied")))
  (check-equal? '(("purelymail/Archive") ("purelymail/INBOX") ("purelymail/Trash")) (map folders '("m1@example.org" "m5@example.net" "m7@example.net")))
  (mail/store:undo)
  (mail/store:undo)
  (check-equal? '(("purelymail/INBOX") ("purelymail/INBOX")) (map folders '("m1@example.org" "m7@example.net"))))

(test "the history keeps the last 100 steps"
  (for-each (lambda (i) (mail/store:add-tags '("m5@example.net") "1 thread" (list (format "n~a" i)))) (iota 101))
  (check-equal? 100 (let loop ([n 0]) (if (null? (mail/store:undo)) n (loop (fx+ n 1)))))
  (check-equal? '("attachment" "n0" "unread") (tags "m5@example.net")))

(test "a file whose name changed after the step read it is found again and moved; one that left the inbox is left"
  (mail-test/maildir:add-message! "purelymail/INBOX"
    (mail-test/maildir:simple-message "e1@x" "Eve <eve@example.net>" "jay@example.org" "One" "Tue, 08 Dec 2026 09:00:00 +0000") "S")
  (mail/store:index!)
  (let ([renamed? #f])
    (define (rename-after next ids)
      (let ([found (next ids)])
        (unless renamed?
          (set! renamed? #t)
          (mail-test/maildir:set-flags! (file-in "purelymail/INBOX" "e1@x") "RS")
          (mail-test/maildir:move-to! (file-in "purelymail/INBOX" "m7@example.net") "purelymail/Elsewhere"))
        found))
    (advice-add! mail/store:%stored rename-after)
    (check-equal? 1 (archive! "e1@x" "m7@example.net"))
    (advice-remove! mail/store:%stored rename-after)
    (check renamed?))
  (check-equal? '("purelymail/Archive") (folders "e1@x"))
  (check (mail-test/maildir:contains? (file-in "purelymail/Archive" "e1@x") ":2,RS"))
  (check-equal? '("purelymail/Elsewhere") (folders "m7@example.net")))

(define (add-work! id)
  (mail-test/maildir:add-message! "work/INBOX"
    (mail-test/maildir:simple-message id "Boss <boss@example.org>" "w@example.org" id "Tue, 08 Dec 2026 09:00:00 +0000")))

(tables:set! mail/store:accounts "work" (mail/store:account [maildir "work"] [addresses "w@example.org"]))
(add-work! "w1@example.org")
(mail/store:index!)

(test "a folder that is missing fails the step, naming it, and none is made"
  (check-equal? #f (archive! "m1@example.org" "w1@example.org"))
  (check-equal? "Could not archive: the folder ~/Mail/work/Archive is missing" (said))
  (check-equal? '("INBOX") (mail-test/maildir:folders "work"))
  (check-equal? '(("purelymail/INBOX") ("work/INBOX")) (map folders '("m1@example.org" "w1@example.org"))))

(mail-test/maildir:make-folder! "work/Archive")
(define work-archive (string-append (mail-test/maildir:mail-root) "/work/Archive/cur"))

(test "a step that fails midway takes back what it did, says why, and leaves nothing to undo"
  (forget-steps!)
  (mail-test/maildir:run! "chmod" "555" work-archive)
  (check-equal? #f (archive! "m1@example.org" "w1@example.org"))
  (check-equal? '(("purelymail/INBOX") ("work/INBOX")) (map folders '("m1@example.org" "w1@example.org")))
  (check (mail-test/maildir:contains? (said) "Could not archive: "))
  (check (not (mail-test/maildir:contains? (said) "~")))
  (check-equal? '() (mail/store:undo))
  (mail-test/maildir:run! "chmod" "755" work-archive))

(test "an undo that fails says why and can be tried again"
  (archive! "w1@example.org")
  (mail-test/maildir:run! "chmod" "555" (string-append (mail-test/maildir:mail-root) "/work/INBOX/cur"))
  (check-equal? #f (mail/store:undo))
  (check (mail-test/maildir:contains? (said) "Could not undo archive of 1 thread: "))
  (check-equal? '("work/Archive") (folders "w1@example.org"))
  (mail-test/maildir:run! "chmod" "755" (string-append (mail-test/maildir:mail-root) "/work/INBOX/cur"))
  (check-equal? '("w1@example.org") (mail/store:undo))
  (check-equal? '("work/INBOX") (folders "w1@example.org")))

(define (while-no-index! thunk)
  (let ([mark (mail-test/maildir:home "no-index")])
    (stub-notmuch! (format "if [ \"$1\" = new ] && [ -e ~a ]; then echo 'No space left on device' >&2; exit 1; fi" mark))
    (mail-test/maildir:write-file! mark "")
    (thunk)
    (delete-file mark)
    (options:unset! mail/store:notmuch-program)))

(test "a move whose index fails stands, says so, and can be undone"
  (while-no-index!
    (lambda ()
      (check-equal? 1 (archive! "w1@example.org"))
      (check-equal? "Archived 1 thread; notmuch did not index it: No space left on device" (said))
      (check-equal? 1 (length (directory-list work-archive)))))
  (mail/store:index!)
  (check-equal? '("work/Archive") (folders "w1@example.org"))
  (check-equal? '("w1@example.org") (mail/store:undo))
  (check-equal? '("work/INBOX") (folders "w1@example.org")))

(define (on-disk folder) (length (mail-test/maildir:folder-files folder)))

(test "a step that fails while notmuch cannot index is taken back too"
  (forget-steps!)
  (mail-test/maildir:run! "chmod" "555" work-archive)
  (let ([before (map on-disk '("purelymail/INBOX" "purelymail/Archive" "work/INBOX"))])
    (while-no-index!
      (lambda ()
        (check-equal? #f (archive! "m1@example.org" "w1@example.org"))
        (check (not (mail-test/maildir:contains? (said) "taken back")))
        (check-equal? before (map on-disk '("purelymail/INBOX" "purelymail/Archive" "work/INBOX"))))))
  (mail-test/maildir:run! "chmod" "755" work-archive)
  (mail/store:index!)
  (check-equal? '(("purelymail/INBOX") ("work/INBOX")) (map folders '("m1@example.org" "w1@example.org")))
  (check-equal? '() (mail/store:undo)))

(test "an undo while notmuch cannot index moves the files back and says so"
  (archive! "w1@example.org")
  (while-no-index!
    (lambda ()
      (check-equal? '("w1@example.org") (mail/store:undo))
      (check-equal? "Undid archive of 1 thread; notmuch did not index it: No space left on device" (said))
      (check-equal? '(1 0) (map on-disk '("work/INBOX" "work/Archive")))))
  (mail/store:index!)
  (check-equal? '("work/INBOX") (folders "w1@example.org")))

(test "what a failed step could not take back says so and stays to undo"
  (forget-steps!)
  (let ([inbox (string-append (mail-test/maildir:mail-root) "/work/INBOX/cur")])
    (define (then-fail next m entries)
      (next m entries)
      (mail-test/maildir:run! "chmod" "555" inbox)
      (error 'test "stopped here"))
    (advice-add! mail/store:%archive-message! then-fail)
    (check-equal? #f (archive! "w1@example.org"))
    (advice-remove! mail/store:%archive-message! then-fail)
    (check (mail-test/maildir:contains? (said) "Could not archive: stopped here. Part of it could not be taken back, which undo tries again: "))
    (mail-test/maildir:run! "chmod" "755" inbox))
  (check-equal? '("w1@example.org") (mail/store:undo))
  (check-equal? '("work/INBOX") (folders "w1@example.org")))

(test "an undo tried again counts no message that the first one put back"
  (archive! "m1@example.org" "w1@example.org")
  (let ([inbox (string-append (mail-test/maildir:mail-root) "/work/INBOX/cur")])
    (mail-test/maildir:run! "chmod" "555" inbox)
    (check-equal? #f (mail/store:undo))
    (mail-test/maildir:run! "chmod" "755" inbox))
  (mail/store:undo)
  (check-equal? "Undid archive of 2 threads" (said))
  (check-equal? '(("purelymail/INBOX") ("work/INBOX")) (map folders '("m1@example.org" "w1@example.org"))))

(test "a message whose old folder is gone stays where it is, and the steps before it can still be undone"
  (mail-test/maildir:add-message! "purelymail/Projects"
    (mail-test/maildir:simple-message "project@x" "Ann <ann@example.net>" "jay@example.org" "Project" "Tue, 08 Dec 2026 09:00:00 +0000") "S")
  (mail/store:index!)
  (archive! "w1@example.org")
  (mail/store:delete '("project@x") "1 thread")
  (mail-test/maildir:run! "rm" "-r" (string-append (mail-test/maildir:mail-root) "/purelymail/Projects"))
  (check-equal? '("project@x") (mail/store:undo))
  (check-equal? "Undid delete of 1 thread; 1 message had moved since" (said))
  (check-equal? '("purelymail/Trash") (folders "project@x"))
  (check-equal? '("w1@example.org") (mail/store:undo))
  (check-equal? '("work/INBOX") (folders "w1@example.org")))

(test "a step cancelled midway takes back what it did"
  (let ([held #f] [moved 0])
    (define (hold next m entries)
      (let ([kept? (next m entries)])
        (set! moved (fx+ moved 1))
        (when (fx= moved 1) (suspend (lambda (resume) (set! held resume))))
        kept?))
    (advice-add! mail/store:%archive-message! hold)
    (let ([task (spawn-task (lambda (restore) (archive! "m1@example.org" "w1@example.org")))])
      (test-runner:wait-until (lambda () held))
      (cancel-task task 'quit)
      (let-values ([(how detail) (join-task task)]) (check-equal? 'cancelled how)))
    (advice-remove! mail/store:%archive-message! hold))
  (mail/store:index!)
  (check-equal? '(("purelymail/INBOX") ("work/INBOX")) (map folders '("m1@example.org" "w1@example.org")))
  (check-equal? '() (mail/store:undo)))
