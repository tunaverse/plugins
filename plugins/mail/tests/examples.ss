#!tuna
(import (tuna) (test) (test-runner) (tables) (options) (hooks) (timers) (buffers) (document)
        (mail store) (mail sync) (mail list) (mail-test maildir) (mail-test server))

(mail-test/maildir:require-programs! '("notmuch" "mbsync" "dovecot" "openssl"))
(mail-test/server:require-sessions!)
(mail-test/maildir:hear!)
(timers:hold-clock!)
(mail-test/server:start! '(("robin@work.example" . "secret") ("robin.vale@gmail.com" . "secret")))

(define (example name file)
  (let ([folder (path-parent (path-parent (module-file '(mail))))])
    (utf8->string (mail-test/maildir:read-file (format "~a/examples/~a/~a" folder name file)))))

(define (starts-with? line start)
  (and (fx>= (string-length line) (string-length start)) (string=? start (substring line 0 (string-length start)))))

;; Only what a local server cannot be told is changed.
(define (mbsyncrc name)
  (apply string-append
    (map (lambda (line)
           (string-append
             (cond
               [(starts-with? line "Host ") (format "Host 127.0.0.1\nPort ~a" (mail-test/server:port))]
               [(starts-with? line "PassCmd ") "PassCmd \"printf secret\""]
               [(starts-with? line "TLSType ") (mail-test/server:tls-lines)]
               [else line])
             "\n"))
         (mail-test/maildir:split-lines (example name "mbsyncrc")))))

(define (set-up! name)
  (mail-test/maildir:run! "rm" "-rf" (mail-test/maildir:mail-root))
  (for-each (lambda (n) (tables:remove! mail/store:accounts n)) (map car (tables:entries mail/store:accounts)))
  (mail-test/maildir:write-file! (mail-test/maildir:home ".mbsyncrc") (mbsyncrc name))
  (mail-test/maildir:write-file! (mail-test/maildir:home ".notmuch-config") (example name "notmuch-config"))
  (let ([block (read (open-input-string (example name "init.ss")))])
    (for-each (lambda (form) (eval form (interaction-environment))) (cdr (assq 'config (cddr block))))))

(define (wrong checks) (map mail/store:check-text (filter (lambda (c) (not (mail/store:check-ok? c))) checks)))

(define (text-after s part)
  (let loop ([i 0])
    (let ([end (fx+ i (string-length part))])
      (if (string=? part (substring s i end)) (substring s end (string-length s)) (loop (fx+ i 1))))))

;; Setting the interval, as the example does, starts a sync at once.
(define (sync!)
  (test-runner:wait-until (lambda () (not (mail/sync:running?))))
  (mail/sync:run)
  (test-runner:wait-until (lambda () (not (mail/sync:running?)))
    (lambda () (mail-test/server:log-text)))
  (check-equal? #f (mail/sync:result-message (mail/sync:last-result))))

(define (channels)
  (let ([d (buffers:document (buffers:find "*mail-sync*"))])
    (filter (lambda (line) (starts-with? line "Channel ")) (mail-test/maildir:split-lines (buffers:text-between d 1 (fx- (document:length d) 1))))))

(define (letter id subject)
  (mail-test/maildir:simple-message id "Dee <dee@vendor.example>" "robin@work.example" subject "Sun, 01 Nov 2026 09:00:00 +0000"))

(define (try-example! name user)
  (set-up! name)
  (let ([folder-lines (wrong (append (mail/store:checks #f) (mail/sync:checks)))])
    (check-equal? 1 (length folder-lines))
    (mail-test/maildir:run! "sh" "-c" (text-after (car folder-lines) "Make it: ")))
  (check-equal? '() (wrong (append (mail/store:checks #f) (mail/sync:checks))))
  (mail-test/server:deliver! user (letter "one@x" "One"))
  (mail-test/server:deliver! user (letter "two@x" "Two"))
  (sync!)
  (check-equal? '() (wrong (mail/store:checks #t)))
  (check-equal? 2 (length (mail/store:search (mail/store:role-query (mail/store:role inbox)) 10 #f))))

(define (check-list! key name)
  (let ([search (tables:ref mail/list:saved-searches key)])
    (check-equal? name (mail/list:saved-search-name search))
    (check-equal? '("One" "Two")
      (list-sort string<?
        (map mail/store:thread-subject
             (mail/store:search (mail/list:saved-search-query search) 10 (mail/list:saved-search-hidden? search)))))))

;; A read mark, a star and a deletion made here, and a message another
;; client marked deleted, which an expunge would remove.
(define (check-server-untouched! user trash)
  (mail-test/server:mark-deleted! user "two@x")
  (let ([before (mail-test/server:messages user)] [folders-before (mail-test/server:folders-of user)])
    (mail/store:tag! '("one@x") '("-unread" "+flagged"))
    (mail-test/maildir:hear!)
    (check-equal? 1 (mail/store:delete '("one@x") "1 thread"))
    (check-equal? (list trash) (mail-test/maildir:message-folders "one@x"))
    (sync!)
    (check-equal? before (mail-test/server:messages user))
    (check-equal? folders-before (mail-test/server:folders-of user))
    (check-equal? 2 (length before))))

(test "the example for any provider fetches every folder, the inbox first, once its one missing folder is made"
  (try-example! "imap" "robin@work.example")
  (check-list! "w" "work inbox")
  (check-equal? '("Archive" "Drafts" "INBOX" "Junk" "Sent" "Trash") (mail-test/maildir:folders "work"))
  (check-equal? '("Channel work-inbox" "Channel work-folders") (channels)))

(test "the example for any provider changes nothing on the server"
  (check-server-untouched! "robin@work.example" "work/Trash"))

(test "a folder deleted on the server fails no sync, and its mail stays here"
  (mail-test/server:make-folder! "robin@work.example" "Projects")
  (mail-test/server:deliver-to! "robin@work.example" "Projects" (letter "project@x" "Project"))
  (sync!)
  (check-equal? '("work/Projects") (mail-test/maildir:message-folders "project@x"))
  (mail-test/server:delete-folder! "robin@work.example" "Projects")
  (sync!)
  (check-equal? '("work/Projects") (mail-test/maildir:message-folders "project@x")))

(define (with-changed-lines text)
  (apply string-append
    (map (lambda (line)
           (string-append
             (cond [(assoc line '(("Sync Pull" . "Sync All") ("Create Near" . "Create Both") ("Expunge Near" . "Expunge Both"))) => cdr] [else line])
             "\n"))
         (mail-test/maildir:split-lines text))))

(test "with the three lines its comment names changed, the example takes each act and its undo to the server"
  (let ([user "robin@work.example"] [ids '("three@x")])
    (define (check-act! act . folders)
      (check-equal? 1 (act ids "1 thread"))
      (sync!)
      (check-equal? folders (mail-test/server:folders-holding user "three@x"))
      (check-equal? ids (mail/store:undo))
      (sync!)
      (check-equal? '("INBOX") (mail-test/server:folders-holding user "three@x"))
      (check-equal? '("work/INBOX") (mail-test/maildir:message-folders "three@x")))
    (check (mail-test/maildir:contains? (example "imap" "mbsyncrc") "Sync All, Create Both\n# and Expunge Both"))
    (mail-test/maildir:write-file! (mail-test/maildir:home ".mbsyncrc") (with-changed-lines (mbsyncrc "imap")))
    (mail-test/server:deliver! user (letter "three@x" "Three"))
    (sync!)
    (check-act! mail/store:archive "Archive")
    (check-act! mail/store:delete "Trash")
    (check-act! mail/store:spam "Junk")))

(test "Gmail's example fetches the inbox first and all mail last, and no label's copies"
  (for-each (lambda (f) (mail-test/server:make-folder! "robin.vale@gmail.com" f))
            '("[Gmail]/All Mail" "[Gmail]/Drafts" "[Gmail]/Trash" "[Gmail]/Spam" "[Gmail]/Sent Mail" "Receipts"))
  (try-example! "gmail" "robin.vale@gmail.com")
  (check-list! "g" "gmail inbox")
  (check-equal? '("INBOX" "[Gmail]/All Mail" "[Gmail]/Drafts" "[Gmail]/Spam" "[Gmail]/Trash") (mail-test/maildir:folders "gmail"))
  (check-equal? '("Channel gmail-inbox" "Channel gmail-folders" "Channel gmail-all-mail") (channels)))

(test "Gmail's example changes nothing on the server"
  (check-server-untouched! "robin.vale@gmail.com" "gmail/[Gmail]/Trash"))

(test "each example fetches by itself every 5 minutes"
  (check-equal? 300 (mail/sync:interval)))

(options:set! mail/sync:interval #f)
(test-runner:wait-until (lambda () (not (mail/sync:running?))))
(timers:release-clock!)
(mail-test/server:stop!)
