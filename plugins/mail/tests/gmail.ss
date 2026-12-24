#!tuna
(import (tuna) (test) (test-runner) (tables) (options) (mail store) (mail-test maildir))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(mail-test/maildir:hear!)

(define inbox "personal-gmail/INBOX")
(define all-mail "personal-gmail/[Gmail]/All Mail")
(define trash "personal-gmail/[Gmail]/Trash")

(define (folders id) (mail-test/maildir:message-folders id))

(define (file-in folder id) (mail-test/maildir:file-in folder id))

(define (letter id subject . sender)
  (mail-test/maildir:simple-message id (if (null? sender) "Gail <gail@example.com>" (car sender)) "me@gmail.com" subject
    "Wed, 09 Dec 2026 09:00:00 +0000"))

(define (add! folder id subject . sender)
  (mail-test/maildir:add-message! folder (apply letter id subject sender)))

(define (both! id subject) (add! inbox id subject) (add! all-mail id subject))

(define (modified path) (time-second (file-modification-time path)))

(both! "g6@example.com" "Trashed later")
(add! inbox "g5@example.com" "Only here")
(mail-test/maildir:notmuch "new")

(test "archive on a removing account deletes each inbox file whose message has another copy outside drafts, trash and spam"
  (check-equal? 1 (mail/store:archive (mail-test/maildir:thread-ids "id:g1@example.com") "1 thread"))
  (check-equal? (list all-mail) (folders "g1@example.com"))
  (check-equal? "Archived 1 thread" (mail-test/maildir:last-said))
  (check-equal? '() (mail/store:search (string-append "id:g1@example.com and (" (mail/store:role-query (mail/store:role inbox)) ")") 100 #f))
  (check-equal? 1 (length (mail/store:search (string-append "id:g1@example.com and (" (mail/store:role-query (mail/store:role archive)) ")") 100 #f))))

(test "a message whose only file is its inbox file keeps it, and the echo says so"
  (check-equal? 0 (mail/store:archive '("g5@example.com") "1 thread"))
  (check-equal? (list inbox) (folders "g5@example.com"))
  (check-equal? "1 message has no other copy and stays in the inbox" (mail-test/maildir:last-said))
  (check-equal? 1 (mail/store:archive '("g5@example.com" "g6@example.com") "2 threads"))
  (check-equal? "Archived 2 threads; 1 message has no other copy and stays in the inbox" (mail-test/maildir:last-said))
  (mail/store:undo))

(test "a copy in the inbox again, in another account, or that another program has deleted is no other copy"
  (add! inbox "g7@example.com" "Twice in the inbox")
  (add! inbox "g7@example.com" "Twice in the inbox")
  (add! inbox "g8@example.com" "In two accounts")
  (add! "purelymail/Archive" "g8@example.com" "In two accounts")
  (both! "g9@example.com" "Deleted meanwhile")
  (mail/store:index!)
  (check-equal? 0 (mail/store:archive '("g7@example.com" "g8@example.com") "2 threads"))
  (check-equal? (list inbox inbox) (folders "g7@example.com"))
  (check-equal? (list inbox "purelymail/Archive") (folders "g8@example.com"))
  (let ([gone? #f])
    (define (delete-after next ids)
      (let ([found (next ids)])
        (unless gone? (set! gone? #t) (delete-file (file-in all-mail "g9@example.com") #t))
        found))
    (advice-add! mail/store:%stored delete-after)
    (check-equal? 0 (mail/store:archive '("g9@example.com") "1 thread"))
    (advice-remove! mail/store:%stored delete-after))
  (check (file-exists? (file-in inbox "g9@example.com"))))

(test "undo of a removing archive copies a kept file back into the inbox; a message trashed on the web since stays in the trash"
  (mail/store:undo)
  (check-equal? 2 (mail/store:archive '("g1@example.com" "g6@example.com") "2 threads"))
  (mail-test/maildir:move-to! (file-in all-mail "g6@example.com") trash)
  (let ([source (file-in all-mail "g1@example.com")])
    (mail-test/maildir:run! "touch" "-t" "202611010900" source)
    (mail/store:undo)
    (check-equal? "Undid archive of 2 threads; 1 message had moved since" (mail-test/maildir:last-said))
    (check-equal? (list inbox all-mail) (folders "g1@example.com"))
    (check-equal? (modified source) (modified (file-in inbox "g1@example.com"))))
  (check-equal? (list trash) (folders "g6@example.com")))

(test "mail comes back to the inbox as a copy of the one in all mail, but not the user's own nor one that is in the trash too"
  (mail/store:archive '("g1@example.com") "1 thread")
  (add! all-mail "own@gmail.com" "My own" "Jay B <me@gmail.com>")
  (add! all-mail "g10@example.com" "In the trash too")
  (add! trash "g10@example.com" "In the trash too")
  (mail/store:index!)
  (check-equal? 1 (mail/store:to-inbox '("g1@example.com" "g6@example.com" "own@gmail.com" "g10@example.com") "4 threads" #f))
  (check-equal? (list inbox all-mail) (folders "g1@example.com"))
  (check-equal? (list trash) (folders "g6@example.com"))
  (check-equal? (list all-mail) (folders "own@gmail.com"))
  (check-equal? (list all-mail trash) (folders "g10@example.com"))
  (check-equal? "Moved 4 threads to the inbox" (mail-test/maildir:last-said)))

(test "undo of a copy into the inbox deletes it, and leaves it when the message has no other file since"
  (mail/store:undo)
  (check-equal? (list all-mail) (folders "g1@example.com"))
  (mail/store:to-inbox '("g1@example.com") "1 thread" #f)
  (let ([kept (file-in all-mail "g1@example.com")])
    (rename-file kept (mail-test/maildir:home "aside"))
    (mail/store:undo)
    (check-equal? (list inbox) (folders "g1@example.com"))
    (check-equal? "Undid move to the inbox of 1 thread; 1 message had moved since" (mail-test/maildir:last-said))
    (rename-file (mail-test/maildir:home "aside") kept)
    (mail/store:index!)))

(test "a copy that fails leaves no part of itself, and the message is where it was"
  (mail/store:archive '("g1@example.com") "1 thread")
  (let ([tmp (string-append (mail-test/maildir:mail-root) "/" inbox "/tmp")])
    (mail-test/maildir:run! "chmod" "555" tmp)
    (check-equal? #f (mail/store:to-inbox '("g1@example.com") "1 thread" #f))
    (mail-test/maildir:run! "chmod" "755" tmp)
    (check (mail-test/maildir:contains? (mail-test/maildir:last-said) "Could not move to the inbox: cp: "))
    (check-equal? '() (directory-list tmp)))
  (check-equal? (list all-mail) (folders "g1@example.com"))
  (mail/store:undo))

(test "delete on Gmail moves the inbox file to the trash, keeping the All Mail copy, and searches leave the message out"
  (check-equal? 1 (mail/store:delete '("g1@example.com") "1 thread"))
  (check-equal? (list all-mail trash) (folders "g1@example.com"))
  (check-equal? '() (mail/store:search "id:g1@example.com" 100 #f))
  (mail/store:undo)
  (check-equal? (list inbox all-mail) (folders "g1@example.com")))

(test "delete of a draft on Gmail moves the file in Drafts"
  (check-equal? 1 (mail/store:delete '("g3@gmail.com") "1 thread"))
  (check-equal? (list all-mail trash) (folders "g3@gmail.com"))
  (mail/store:undo)
  (check-equal? (list all-mail "personal-gmail/[Gmail]/Drafts") (folders "g3@gmail.com")))

(test "spam on Gmail moves the inbox file to the spam folder"
  (check-equal? 1 (mail/store:spam '("g5@example.com") "1 thread"))
  (check-equal? '("personal-gmail/[Gmail]/Spam") (folders "g5@example.com")))

(test "archive on a removing account deletes an inbox file mbsync renamed after the step read it"
  (let ([renamed? #f])
    (define (rename-after next ids)
      (let ([found (next ids)])
        (unless renamed?
          (set! renamed? #t)
          (let ([file (file-in inbox "g1@example.com")])
            (rename-file file (string-append (path-parent file) "/renamed-" (path-last file)))))
        found))
    (advice-add! mail/store:%stored rename-after)
    (check-equal? 1 (mail/store:archive '("g1@example.com") "1 thread"))
    (advice-remove! mail/store:%stored rename-after))
  (check-equal? "Archived 1 thread" (mail-test/maildir:last-said))
  (check-equal? (list all-mail) (folders "g1@example.com")))

(test "archive keeps the inbox file when the other copy goes while a renamed one is looked for"
  (both! "g11@example.com" "Both renamed and deleted")
  (mail/store:index!)
  (let ([renamed? #f] [deleted? #f])
    (define (rename-after next ids)
      (let ([found (next ids)] [file (file-in inbox "g11@example.com")])
        (rename-file file (string-append (path-parent file) "/renamed-" (path-last file)))
        (set! renamed? #t)
        found))
    (define (delete-during next hooks?)
      (when (and renamed? (not deleted?))
        (set! deleted? #t)
        (delete-file (file-in all-mail "g11@example.com") #t))
      (next hooks?))
    (advice-add! mail/store:%stored rename-after)
    (advice-add! mail/store:%index! delete-during)
    (check-equal? 0 (mail/store:archive '("g11@example.com") "1 thread"))
    (advice-remove! mail/store:%stored rename-after)
    (advice-remove! mail/store:%index! delete-during)
    (check deleted?))
  (check-equal? "1 message has no other copy and stays in the inbox" (mail-test/maildir:last-said))
  (check-equal? (list inbox) (folders "g11@example.com")))

(define (while-no-index! thunk)
  (let ([stub (mail-test/maildir:home "bin" "notmuch-stub")])
    (mail-test/maildir:write-file! stub "#!/bin/sh\n[ \"$1\" = new ] && { echo 'No space left on device' >&2; exit 1; }\nexec notmuch \"$@\"\n")
    (mail-test/maildir:run! "chmod" "+x" stub)
    (options:set! mail/store:notmuch-program stub)
    (thunk)
    (options:unset! mail/store:notmuch-program)))

(define (failing-second! procedure thunk)
  (let ([calls 0])
    (define (fail next . arguments)
      (set! calls (fx+ calls 1))
      (if (fx= calls 2) (error 'test "disk full") (apply next arguments)))
    (advice-add! procedure fail)
    (thunk)
    (advice-remove! procedure fail)))

(test "copies made and inbox files deleted are taken back when a step fails and notmuch cannot index"
  (both! "g12@example.com" "Full disk one")
  (both! "g13@example.com" "Full disk two")
  (mail/store:index!)
  (let ([ids '("g12@example.com" "g13@example.com")] [in-inbox (lambda () (length (mail-test/maildir:folder-files inbox)))])
    (define (check-nothing-left! act procedure)
      (let ([before (in-inbox)])
        (while-no-index! (lambda () (failing-second! procedure (lambda () (check-equal? #f (act))))))
        (check (not (mail-test/maildir:contains? (mail-test/maildir:last-said) "taken back")))
        (check-equal? before (in-inbox))
        (mail/store:index!)))
    (check-nothing-left! (lambda () (mail/store:archive ids "2 threads")) mail/store:%archive-message!)
    (check-equal? 2 (mail/store:archive ids "2 threads"))
    (check-nothing-left! (lambda () (mail/store:to-inbox ids "2 threads" #f)) mail/store:%move-to-inbox!)))
