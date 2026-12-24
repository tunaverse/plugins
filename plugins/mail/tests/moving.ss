#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (processes) (saved) (tables) (mail store) (mail accounts) (mail drives) (mail sync)
        (mail-test maildir) (mail-test sending) (mail-test kept))

(mail-test/maildir:require-programs! '("notmuch"))

(define old mail-test/kept:old)
(define new mail-test/kept:new)

(define (refusal thunk) (guard (c [(error? c) (condition-message c)]) (thunk) 'done))

(define (moved) (map file-exists? (list old new)))

(define (count) (mail/store:count "*" #t))

(mail-test/kept:stub-mbsync!)
(mail-test/kept:add-accounts!)

(define all (count))

(test "a folder that holds mail or anything else, is inside the present one or is the present one is refused, and nothing moves"
  (mail-test/maildir:run! "mkdir" "-p" (mail-test/maildir:home "other/box/cur"))
  (mail-test/maildir:write-file! (mail-test/maildir:home "papers/letter.txt") "Dear Ann")
  (check-equal? '("~/other holds mail already" "~/papers is not empty" "One of ~/Mail and ~/Mail/deep is inside the other" "The mail is in ~/Mail already")
    (map (lambda (to) (refusal (lambda () (mail/accounts:move! to))))
         (list (mail-test/maildir:home "other") (mail-test/maildir:home "papers") (string-append old "/deep") old)))
  (check (mail-test/kept:whole? old)))

(define (check-moved! from to)
  (mail-test/kept:wait-until-fetched!)
  (check-equal? to (mail/accounts:folder))
  (check (mail-test/kept:whole? to))
  (check-equal? #f (file-exists? from))
  (check-equal? all (count))
  (check-equal? 0 (mail/store:index!))
  (check-equal? '() (filter (lambda (name) (mail-test/maildir:starts-with? name ".tuna")) (directory-list to))))

(test "on the same drive the folder is renamed, tags and all"
  (mail/store:tag! (list (string-append "1-" (car mail-test/kept:addresses))) '("+kept"))
  (override-set! mail/accounts:%run! (lambda (program . arguments) (error 'moving "copied")))
  (mail/accounts:move! new)
  (override-remove! mail/accounts:%run!)
  (check-moved! old new)
  (check-equal? 1 (mail/store:count "tag:kept" #t)))

(override-set! mail/drives:same? (lambda (a b) #f))

(test "to another drive it is copied whole, and only then deleted"
  (let ([before-deletion #f])
    (define (note next from) (set! before-deletion (map mail-test/kept:whole? (list old new))) (next from))
    (advice-add! mail/accounts:%delete-old! note)
    (mail/accounts:move! old)
    (advice-remove! mail/accounts:%delete-old! note)
    (check-equal? '(#t #t) before-deletion))
  (check-moved! new old)
  (check-equal? 1 (mail/store:count "tag:kept" #t)))

(test "to a folder of the user's own on a drive whose top folder is another's, and back; with the drive gone there, nothing runs"
  (let ([mount (mail-test/maildir:home "mounted")] [there (mail-test/maildir:home "mounted" "robin" "Mail")])
    (mail-test/maildir:run! "mkdir" "-p" (path-parent there))
    (mail-test/maildir:run! "chmod" "500" mount)
    (mail/accounts:move! there)
    (check-moved! old there)
    (rename-file mount (mail-test/maildir:home "unplugged"))
    (mail-test/maildir:run! "mkdir" "-m" "500" mount)
    (check-equal? there (mail/accounts:missing-folder))
    (mail-test/kept:forget-runs!)
    (mail/sync:run)
    (mail-test/kept:wait-until-fetched!)
    (check-equal? '() (mail-test/kept:ran))
    (check-equal? '() (directory-list mount))
    (delete-directory mount)
    (rename-file (mail-test/maildir:home "unplugged") mount)
    (mail/accounts:move! old)
    (check-moved! there old)
    (mail-test/maildir:run! "chmod" "700" mount)))

(test "with too little room there nothing is copied"
  (override-set! mail/drives:room (lambda (path) (if (string=? path new) 1000 (expt 10 12))))
  (check-equal? "There is no room for the mail on the drive of ~/Big drive/Mail" (refusal (lambda () (mail/accounts:move! new))))
  (override-remove! mail/drives:room)
  (check (mail-test/kept:whole? old))
  (check-equal? #f (file-exists? new)))

(test "a copy that fails, or a mailbox that changes meanwhile, leaves the mail where it was and no part of the copy"
  (define (try-with! instead)
    (define (advice next program . arguments) (instead next program arguments))
    (advice-add! mail/accounts:%run! advice)
    (let ([said (refusal (lambda () (mail/accounts:move! new)))])
      (advice-remove! mail/accounts:%run! advice)
      (mail-test/kept:wait-until-fetched!)
      (check-equal? old (mail/accounts:folder))
      (check (file-exists? old))
      (check-equal? '() (if (file-directory? new) (directory-list new) '()))
      said))
  (check-equal? "No space left on device"
    (try-with! (lambda (next program arguments)
                 (next "cp" "-pPR" (cadr arguments) (car (last-pair arguments)))
                 (error 'moving "No space left on device"))))
  (let ([extra (string-append old "/" (car mail-test/kept:addresses) "/INBOX/new/9.late")])
    (check-equal? "The mail changed while it was copied, so it stays where it was"
      (try-with! (lambda (next program arguments)
                   (apply next program arguments)
                   (when (string=? program "cp") (mail-test/maildir:write-file! extra "Subject: late\n\n")))))
    (delete-file extra))
  (check (mail-test/kept:whole? old)))

(test "a quit while it copies leaves the mail where it was, and fetching goes on"
  (let* ([copying? #f]
         [advice (lambda (next program . arguments) (set! copying? #t) (suspend (lambda (resume) (void))))])
    (advice-add! mail/accounts:%run! advice)
    (let ([t (spawn-task (lambda (restore) (guard (c [(cancelled? c) 'quit]) (mail/accounts:move! new))))])
      (test-runner:wait-until (lambda () copying?))
      (check (mail/accounts:changing?))
      (mail-test/kept:forget-runs!)
      (mail/sync:run)
      (check-equal? #f (mail/sync:running?))
      (cancel-task t)
      (let-values ([(how detail) (join-task t)]) (check-equal? '(quit) detail)))
    (advice-remove! mail/accounts:%run! advice)
    (test-runner:wait-until (lambda () (not (mail/accounts:changing?))))
    (test-runner:wait-until (lambda () (pair? (mail-test/kept:ran))))
    (mail-test/kept:wait-until-fetched!)
    (check (mail-test/kept:whole? old))
    (check-equal? '() (if (file-directory? new) (directory-list new) '()))))

(test "what a key does to mail while it is copied waits, and is done where the mail then is"
  (let ([id (string-append "2-" (cadr mail-test/kept:addresses))] [tagged #f])
    (define (advice next program . arguments)
      (when (string=? program "cp") (set! tagged (spawn-task (lambda (restore) (mail/store:tag! (list id) '("-unread"))))))
      (apply next program arguments))
    (advice-add! mail/accounts:%run! advice)
    (mail/accounts:move! new)
    (advice-remove! mail/accounts:%run! advice)
    (join-task tagged)
    (check-equal? new (mail/accounts:folder))
    (check-equal? 1 (length (filter (lambda (name) (mail-test/maildir:contains? name ":2,S")) (directory-list (string-append new "/" (cadr mail-test/kept:addresses) "/INBOX/cur"))))))
  (mail-test/maildir:run! "sh" "-c" "for f in \"$1\"/*; do mv \"$f\" \"$2\"/\"$(basename \"$f\" :2,S)\"; done" "sh"
    (string-append new "/" (cadr mail-test/kept:addresses) "/INBOX/cur") (string-append new "/" (cadr mail-test/kept:addresses) "/INBOX/new"))
  (mail-test/kept:wait-until-fetched!)
  (mail/accounts:move! old)
  (mail-test/kept:wait-until-fetched!))

(test "with the present folder gone it turns to one that holds these accounts' mail, and to no other"
  (let ([away (mail-test/maildir:home "other name")])
    (rename-file old away)
    (check-equal? "~/other does not hold the mail of these accounts" (refusal (lambda () (mail/accounts:move! (mail-test/maildir:home "other")))))
    (check-equal? "~/new one does not hold the mail of these accounts" (refusal (lambda () (mail/accounts:move! (mail-test/maildir:home "new one")))))
    (mail/accounts:move! away)
    (mail-test/kept:wait-until-fetched!)
    (check-equal? away (mail/accounts:folder))
    (check (mail-test/kept:whole? away))
    (check-equal? #f (mail/accounts:missing-folder))))

;; Saved as the folder it was before someone put it elsewhere and left a
;; link in its place.
(define (link-in-place! real)
  (mail/accounts:move! (mail-test/maildir:home real))
  (mail-test/kept:wait-until-fetched!)
  (mail-test/maildir:run! "ln" "-s" real (mail-test/maildir:home "link"))
  (saved:set! mail/accounts:%folder (mail-test/maildir:home "link"))
  (mail/accounts:prepare!))

(test "a mail folder that is a link, to a place beside it, moves as what it leads to, to another drive and on the same"
  (for-each
    (lambda (real same-drive? to)
      (link-in-place! real)
      (override-set! mail/drives:same? (lambda (a b) same-drive?))
      (mail/accounts:move! (mail-test/maildir:home "sub" to))
      (override-set! mail/drives:same? (lambda (a b) #f))
      (mail-test/kept:wait-until-fetched!)
      (check (mail-test/kept:whole? (mail-test/maildir:home "sub" to)))
      (check-equal? #f (mail/accounts:missing-folder))
      (check-equal? '(#f #f) (map (lambda (name) (file-exists? (mail-test/maildir:home name) #f)) (list real "link"))))
    '("one real" "two real") '(#f #t) '("Copied" "Renamed")))

(test "the last account's mail deleted beside mail that is kept leaves the index of the kept mail alone"
  (let ([root (mail/accounts:folder)] [settings (mail-test/maildir:home "notmuch-to-look")])
    (define (indexed address)
      (let-values ([(status out err)
                    (processes:run "notmuch" (list "count" (string-append "to:" address)) #f
                      (processes:options [separate-stderr #t] [environment (list (cons "NOTMUCH_CONFIG" settings))]))])
        (string->number (car (mail-test/maildir:split-lines (utf8->string out))))))
    (mail-test/maildir:write-file! settings (format "[database]\npath=~a\n" root))
    (check-equal? '(20 20) (map indexed mail-test/kept:addresses))
    (mail/accounts:remove! (car (mail/accounts:all)) #f)
    (mail/accounts:remove! (car (mail/accounts:all)) #t)
    (check-equal? '(20 0) (map indexed mail-test/kept:addresses))
    (check-equal? '("passwords") (directory-list mail/accounts:settings-folder))))

(define (killed-at point drive after)
  (test (format "Tuna killed ~a leaves one whole copy, and the next start fetches into no part of it" point)
    (let ([home (mail-test/maildir:home "killed" drive (list->string (map (lambda (c) (if (char=? c #\space) #\- c)) (string->list point))))])
      (mail-test/maildir:write-file! (string-append home "/point") point)
      (mail-test/maildir:write-file! (string-append home "/drive") drive)
      (let-values ([(status errors) (test-runner:run-file "moving/moving.ss" home)])
        (check-equal? 137 status))
      (let-values ([(status errors) (test-runner:run-file after home)])
        (check-equal? 0 status)
        (check-equal? "" errors)))))

(for-each (lambda (point) (killed-at point "another" "moving/after.ss"))
  '("with half of it copied" "once the copy is written" "once the copy stands in its place" "once it has turned to the new folder"
    "with half of the old mail deleted"))
(for-each (lambda (point) (killed-at point "the same" "moving/after.ss")) '("before it turns to the new folder" "once it has turned to the new folder"))
(killed-at "with half of a removed account's mail deleted" "the same" "moving/removed.ss")
