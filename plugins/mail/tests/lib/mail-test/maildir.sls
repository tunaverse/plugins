#!tuna
(plugin (mail-test maildir))
(import (processes) (options) (tables) (ask) (test-runner) (mail store) (mail send))

(define (require-programs! programs)
  (let ([missing (filter (lambda (program) (not (processes:program-path program))) programs)])
    (unless (null? missing)
      (test-runner:skip-file (format "~{~a~^, ~} not installed" missing)))))

(define (home . parts) (apply string-append (getenv "HOME") (map (lambda (p) (string-append "/" p)) parts)))

(define (mail-root) (home "Mail"))

(define (run! program . arguments)
  (let-values ([(status output errors)
                (processes:run program arguments #f (processes:options [separate-stderr #t]))])
    (unless (eqv? status 0)
      (error 'mail-test/maildir:run! (utf8->string errors) (cons program arguments)))
    (utf8->string output)))

(define (notmuch . arguments) (apply run! "notmuch" arguments))

(define (notmuch-line . arguments) (car (split-lines (apply notmuch arguments))))

(define (write-file! path text)
  (run! "mkdir" "-p" (path-parent path))
  (call-with-port (open-file-output-port path (file-options no-fail))
    (lambda (p) (put-bytevector p (if (string? text) (string->utf8 text) text)))))

(define (read-file path)
  (call-with-port (open-file-input-port path) (lambda (p) (let ([b (get-bytevector-all p)]) (if (eof-object? b) #vu8() b)))))

(define (notmuch-config! . options)
  (let ([option (lambda (name default) (let ([p (assq name options)]) (if p (cdr p) default)))])
    (write-file! (home ".notmuch-config")
      (string-append
        "[database]\npath=" (mail-root) "\n\n"
        "[user]\nname=Jay B\nprimary_email=jay@example.org\nother_email=" (option 'other-email "hello@example.org;me@gmail.com") "\n\n"
        "[new]\ntags=unread;\nignore=.mbsyncstate;.mbsyncstate.journal;.mbsyncstate.new;.mbsyncstate.lock;.uidvalidity\n\n"
        "[search]\nexclude_tags=deleted;spam;\n\n"
        "[maildir]\nsynchronize_flags=" (option 'synchronize-flags "true") "\n"))))

(define (make-folder! folder)
  (for-each (lambda (sub) (run! "mkdir" "-p" (string-append (mail-root) "/" folder "/" sub))) '("cur" "new" "tmp")))

(define %made 0)

(define (add-message! folder text . flags)
  (make-folder! folder)
  (set! %made (fx+ %made 1))
  (let ([path (if (null? flags)
                  (format "~a/~a/new/1796300~3,'0d.~a_1.lab,U=~a" (mail-root) folder %made %made %made)
                  (format "~a/~a/cur/1796300~3,'0d.~a_1.lab,U=~a:2,~a" (mail-root) folder %made %made %made (car flags)))])
    (write-file! path text)
    path))

(define (message-text headers body)
  (apply string-append
    (append (map (lambda (h) (string-append (car h) ": " (cdr h) "\n")) headers) (list "\n" body))))

(define (simple-message id from to subject date . more)
  (message-text (append (list (cons "From" from) (cons "To" to) (cons "Subject" subject)
                              (cons "Message-ID" (string-append "<" id ">")) (cons "Date" date))
                        more)
                (string-append "Text of " subject ".\n")))

(define (folder-files folder)
  (list-sort string<?
    (apply append
      (map (lambda (sub)
             (let ([path (string-append (mail-root) "/" folder "/" sub)])
               (if (file-directory? path) (map (lambda (f) (string-append sub "/" f)) (directory-list path)) '())))
           '("cur" "new")))))

(define (folders account)
  (let ([root (string-append (mail-root) "/" account "/")])
    (list-sort string<?
      (map (lambda (path) (substring path (string-length root) (fx- (string-length path) 4)))
           (split-lines (run! "find" (string-append (mail-root) "/" account) "-type" "d" "-name" "cur"))))))

(define (message-tags id)
  (let ([line (notmuch "search" "--output=tags" "--exclude=false" (string-append "id:" id))])
    (list-sort string<? (filter (lambda (s) (not (string=? s ""))) (split-lines line)))))

(define (message-folders id)
  (list-sort string<?
    (map (lambda (path)
           (let* ([relative (substring path (fx+ (string-length (mail-root)) 1) (string-length path))]
                  [cut (let loop ([i (fx- (string-length relative) 1)] [slashes 0])
                         (cond [(fx< i 0) 0]
                               [(char=? (string-ref relative i) #\/) (if (fx= slashes 1) i (loop (fx- i 1) (fx+ slashes 1)))]
                               [else (loop (fx- i 1) slashes)]))])
             (substring relative 0 cut)))
         (split-lines (notmuch "search" "--output=files" "--exclude=false" (string-append "id:" id))))))

(define (files-in folder id)
  (filter (lambda (f) (contains? f (string-append "/" folder "/")))
    (split-lines (notmuch "search" "--output=files" "--exclude=false" (string-append "id:" id)))))

(define (file-in folder id) (let ([files (files-in folder id)]) (and (pair? files) (car files))))

(define (set-flags! path flags)
  (let* ([info (let loop ([i (fx- (string-length path) 3)]) (if (string=? (substring path i (fx+ i 3)) ":2,") i (loop (fx- i 1))))]
         [renamed (string-append (substring path 0 info) ":2," flags)])
    (rename-file path renamed)
    renamed))

(define (move-to! path folder)
  (make-folder! folder)
  (rename-file path (string-append (mail-root) "/" folder "/cur/" (path-last path) (if (contains? path ":2,") "" ":2,"))))

(define (split-lines s)
  (let loop ([start 0] [i 0] [lines '()])
    (cond
      [(fx= i (string-length s)) (reverse (if (fx= start i) lines (cons (substring s start i) lines)))]
      [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) lines))]
      [else (loop start (fx+ i 1) lines)])))

(define (use-accounts!)
  (tables:set! mail/store:accounts "personal-gmail"
    (mail/store:account [maildir "personal-gmail"] [addresses "me@gmail.com"] [from-name "Jay B"] [preset gmail]))
  (tables:set! mail/store:accounts "purelymail"
    (mail/store:account [maildir "purelymail"] [addresses "jay@example.org" "hello@example.org"])))

(define (sample!)
  (run! "rm" "-rf" (mail-root))
  (notmuch-config!)
  (for-each make-folder!
    '("purelymail/INBOX" "purelymail/Sent" "purelymail/Drafts" "purelymail/Trash" "purelymail/Junk" "purelymail/Archive"
      "personal-gmail/INBOX" "personal-gmail/[Gmail]/All Mail" "personal-gmail/[Gmail]/Drafts"
      "personal-gmail/[Gmail]/Trash" "personal-gmail/[Gmail]/Spam"))
  (add-message! "purelymail/INBOX"
    (simple-message "m1@example.org" "Alice Example <alice@example.org>" "Jay B <jay@example.org>" "Lunch?"
                    "Tue, 01 Dec 2026 09:00:00 +0000"))
  (add-message! "purelymail/Sent"
    (simple-message "m2@example.org" "Jay B <jay@example.org>" "Alice Example <alice@example.org>" "Re: Lunch?"
                    "Tue, 01 Dec 2026 10:00:00 +0000" (cons "In-Reply-To" "<m1@example.org>") (cons "References" "<m1@example.org>"))
    "S")
  (add-message! "purelymail/INBOX"
    (simple-message "m3@example.se" "=?iso-8859-1?q?Bj=F6rn?= <bjorn@example.se>" "Jay <jay@example.org>, Carol <carol@example.org>"
                    "Invoice 331" "Wed, 02 Dec 2026 09:00:00 +0000" (cons "Cc" "hello@example.org"))
    "FS")
  (add-message! "purelymail/INBOX"
    (message-text '(("From" . "Shop <news@shop.example>") ("To" . "jay@example.org") ("Subject" . "Sale")
                    ("Message-ID" . "<m4@shop.example>") ("Date" . "Thu, 03 Dec 2026 09:00:00 +0000") ("MIME-Version" . "1.0")
                    ("Content-Type" . "text/html; charset=iso-8859-1") ("Content-Transfer-Encoding" . "quoted-printable"))
                  "<p>Caf=E9 sale</p>\n"))
  (add-message! "purelymail/INBOX"
    (message-text '(("From" . "Dan <dan@example.net>") ("To" . "jay@example.org") ("Subject" . "Report")
                    ("Message-ID" . "<m5@example.net>") ("Date" . "Fri, 04 Dec 2026 09:00:00 +0000") ("MIME-Version" . "1.0")
                    ("Content-Type" . "multipart/mixed; boundary=\"b1\""))
                  (string-append
                    "--b1\nContent-Type: text/plain; charset=utf-8\n\nSee the report.\n"
                    "--b1\nContent-Type: application/pdf\nContent-Disposition: attachment; filename*=UTF-8''r%C3%A9port%E2%80%AE.pdf\n"
                    "Content-Transfer-Encoding: base64\n\nJVBERi0xLjQgZmFrZSBhdHRhY2htZW50\n--b1--\n")))
  (add-message! "purelymail/INBOX"
    (message-text '(("From" . "Eve <eve@example.net>") ("To" . "jay@example.org") ("Subject" . "Broken")
                    ("Message-ID" . "<m6@example.net>") ("Date" . "Sat, 05 Dec 2026 09:00:00 +0000") ("MIME-Version" . "1.0")
                    ("Content-Type" . "multipart/mixed; boundary=\"never-closed\""))
                  "--never-closed\nContent-Type: text/plain\n\nStill readable.\n")
    "S")
  (add-message! "purelymail/INBOX"
    (simple-message "m7@example.net" "Frank <frank@example.net>" "hello@example.org" "Re: Re: Re: plans"
                    "Sun, 06 Dec 2026 09:00:00 +0000" (cons "Cc" "Gina <gina@example.net>") (cons "Reply-To" "Rae <rae@example.net>"))
    "S")
  (add-message! "purelymail/Sent"
    (simple-message "m10@example.org" "Jay B <jay@example.org>"
                    "Alice Example <alice@example.org>, Dan <dan@example.net>, Carol Alder <carol@example.org>"
                    "Plans" "Mon, 07 Dec 2026 09:00:00 +0000")
    "S")
  (add-message! "purelymail/Trash"
    (simple-message "m8@example.org" "Old Shop <old@shop.example>" "jay@example.org" "Old receipt" "Sun, 01 Nov 2026 09:00:00 +0000"))
  (let ([g1 (simple-message "g1@example.com" "Gail <gail@example.com>" "me@gmail.com" "Gmail hello" "Tue, 01 Dec 2026 11:00:00 +0000")])
    (add-message! "personal-gmail/INBOX" g1)
    (add-message! "personal-gmail/[Gmail]/All Mail" g1))
  (add-message! "personal-gmail/[Gmail]/All Mail"
    (simple-message "g2@example.com" "Gail <gail@example.com>" "me@gmail.com" "Re: Gmail hello" "Tue, 01 Dec 2026 12:00:00 +0000"
                    (cons "In-Reply-To" "<g1@example.com>") (cons "References" "<g1@example.com>"))
    "S")
  (add-message! "personal-gmail/[Gmail]/Trash"
    (simple-message "g4@example.com" "Gail <gail@example.com>" "me@gmail.com" "Re: Gmail hello" "Tue, 01 Dec 2026 12:30:00 +0000"
                    (cons "In-Reply-To" "<g2@example.com>") (cons "References" "<g1@example.com> <g2@example.com>"))
    "S")
  (let ([g3 (simple-message "g3@gmail.com" "Jay B <me@gmail.com>" "gail@example.com" "Draft to Gail" "Tue, 01 Dec 2026 13:00:00 +0000")])
    (add-message! "personal-gmail/[Gmail]/Drafts" g3 "DS")
    (add-message! "personal-gmail/[Gmail]/All Mail" g3 "DS"))
  (add-message! "personal-gmail/[Gmail]/Spam"
    (simple-message "s1@scam.biz" "Jay B <me@gmail.com>" "Victor Scam <victor@scam.biz>" "You won" "Tue, 01 Dec 2026 14:00:00 +0000"))
  (notmuch "new")
  (use-accounts!))

;; A set-up in which nothing is wrong with sending, whether msmtp is
;; installed or not.
(define (stub-msmtp! . arguments)
  (let ([path (home "bin" "msmtp")])
    (write-file! path "#!/bin/sh\n[ \"$1\" = --version ] && echo 'msmtp version 1.8.32'\necho 'account chosen by envelope from address'\n")
    (run! "chmod" "+x" path)
    (options:set! mail/send:program (cons path arguments))))

(define %said '())

(define (hear!)
  (set! %said '())
  (options:set! ask:message-writer (lambda (text) (set! %said (cons text %said)))))

(define (said) (reverse %said))

(define (last-said) (and (pair? %said) (car %said)))

(define (forget-said!) (set! %said '()))

(define (thread-of query)
  (let ([found (mail/store:search query 100 #t)])
    (unless (fx= (length found) 1) (error 'mail-test/maildir:thread-of "not one thread" query (length found)))
    (car found)))

(define (thread-ids . queries) (apply append (map (lambda (q) (mail/store:thread-ids (thread-of q))) queries)))

(define (thread-messages thread-id hidden?)
  (let ([found '()])
    (mail/store:read-messages (mail/store:thread-message-ids thread-id hidden?) (lambda (m) (set! found (cons m found)) #t))
    found))

(define messages-with
  (case-lambda
    [(id) (messages-with id #f)]
    [(id hidden?) (thread-messages (mail/store:thread-id (thread-of (string-append "id:" id))) hidden?)]))

(define (contains? s part)
  (let ([n (string-length s)] [m (string-length part)])
    (let loop ([i 0]) (cond [(fx> (fx+ i m) n) #f] [(string=? (substring s i (fx+ i m)) part) #t] [else (loop (fx+ i 1))]))))

(define (starts-with? s prefix)
  (and (fx>= (string-length s) (string-length prefix)) (string=? (substring s 0 (string-length prefix)) prefix)))
