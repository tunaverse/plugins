#!tuna
(plugin (mail-test kept))
(import (processes) (tables) (options) (ask) (test-runner) (mail store) (mail servers) (mail sign-in) (mail accounts) (mail sync) (mail-test maildir) (mail-test sending))

(define addresses '("robin@work.example" "dee@home.example"))

(define old (mail-test/maildir:home "Mail"))
(define new (mail-test/maildir:home "Big drive" "Mail"))

(define %ran (mail-test/maildir:home "ran"))

;; Nothing is fetched: what counts is whether anything would have been.
(define (stub-mbsync!)
  (let ([path (mail-test/maildir:home "bin" "mbsync")])
    (mail-test/maildir:write-file! path
      (format "#!/bin/sh\n[ \"$1\" = --version ] && { echo 'isync 1.5.1'; exit 0; }\necho \"$@\" >> '~a'\n" %ran))
    (mail-test/maildir:run! "chmod" "+x" path)
    (putenv "PATH" (string-append (mail-test/maildir:home "bin") ":" (getenv "PATH")))))

(define (ran) (if (file-exists? %ran) (mail-test/maildir:split-lines (utf8->string (mail-test/maildir:read-file %ran))) '()))

(define (forget-runs!) (when (file-exists? %ran) (delete-file %ran)))

(define (wait-until-fetched!) (test-runner:wait-until (lambda () (not (mail/sync:running?)))))

(define %most 20)

(define (%message-name i) (format "1796400~3,'0d.~a.server" i i))

(define (names) (list-sort string<? (map %message-name (iota %most))))

(define (%fill! folder address)
  (mail-test/maildir:run! "mkdir" "-p" (string-append folder "/cur") (string-append folder "/new") (string-append folder "/tmp"))
  (mail-test/maildir:write-file! (string-append folder "/.mbsyncstate") "")
  (for-each
    (lambda (i)
      (mail-test/maildir:write-file! (string-append folder "/new/" (%message-name i))
        (mail-test/maildir:simple-message (format "~a-~a" i address) "Ann <ann@example.net>" address "Kept" "Sun, 01 Nov 2026 09:00:00 +0000")))
    (iota %most)))

(define (add-accounts!)
  (options:set! ask:message-writer (lambda (text) (void)))
  (for-each
    (lambda (address)
      (mail/accounts:add!
        (mail/accounts:make address "Robin" (make-server "imap.home.example" 993 'tls 'whole) (make-server "smtp.home.example" 465 'tls 'whole) #t
          (mail/sign-in:make-mailbox '((sent . "Sent") (archive . "Archive")) #f 0 #f))
        "secret" old)
      (%fill! (string-append old "/" address "/INBOX") address))
    addresses)
  (wait-until-fetched!)
  (mail/store:index!))

(define (whole? root)
  (for-all
    (lambda (address)
      (let ([folder (string-append root "/" address "/INBOX/new")])
        (and (file-directory? folder) (equal? (names) (list-sort string<? (directory-list folder))))))
    addresses))
