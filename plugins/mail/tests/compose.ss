#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-user) (test-runner) (buffers) (document) (views) (layout) (files) (options) (tables) (keys) (editing) (browse-url) (completion) (echo-area) (file-picker)
        (modes) (mail) (mail store) (mail sync) (mail send) (mail list) (mail compose) (mail-test maildir) (mail-test screens) (mail-test writing))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(mail-test/maildir:stub-msmtp! "--file=/none")
(mail-test/writing:use-accounts!)
(options:set! mail/sync:command #f)

(define text mail-test/writing:text)
(define shown-name mail-test/screens:shown-name)

(define (before-point)
  (let ([b (mail-test/screens:shown)]) (buffers:text-between (buffers:document b) 1 (views:point (mail-test/screens:view)))))

(define new-text "From: Jay B <jay@example.org>\nTo: \nCc: \nSubject: \n\n\n\n-- \nJay\n")

(define (end-of-line! part)
  (views:set-point! (mail-test/screens:view) (fx+ (mail-test/screens:position-of (mail-test/screens:shown) part) (string-length part))))

(define (list-lines) (map test-user:element-text (mail-test/screens:elements "mail-list-line")))

(mail:mail)
(test-user:settle)

(test "m in a list starts a draft from the first account, with its signature and point in To, and closed unchanged it leaves nothing"
  (mail-test/writing:press-until-draft! "m")
  (check-equal? new-text (text))
  (check-equal? "From: Jay B <jay@example.org>\nTo: " (before-point))
  (check-equal? "*draft: no subject*" (shown-name))
  (check-equal? 1 (length (mail-test/writing:folders)))
  (check-equal? "700\n" (mail-test/maildir:run! "stat" "-c" "%a" (mail-test/writing:folder)))
  (check-equal? "600\n" (mail-test/maildir:run! "stat" "-c" "%a" (string-append (mail-test/writing:folder) "/draft.tunamail")))
  (mail-test/writing:press-until-closed! "C-x k RET")
  (check-equal? "*mail: inbox*" (shown-name))
  (check-equal? '() (mail-test/writing:folders)))

(test "keys typed as fast as a hand can after m, r or f go to the draft, not to the list or the thread, where d deletes"
  (define (typed-into! keys part)
    (mail-test/writing:press-until-draft! keys)
    (mail-test/screens:wait-until (lambda () (mail-test/maildir:contains? (text) part)))
    (mail/compose:%close! (mail-test/screens:shown))
    (test-user:settle))
  (let ([before (mail-test/screens:lines)])
    (typed-into! "m d a d" "To: dad\n")
    (check-equal? before (mail-test/screens:lines))
    (mail-test/screens:open-thread! "Report")
    (typed-into! "r d a d" "\n\ndad\n\nOn ")
    (typed-into! "f d a d" "To: dad\n")
    (test-user:press! "q")
    (test-user:settle)
    (check-equal? before (mail-test/screens:lines))
    (for-each mail/send:delete-draft! (map (lambda (name) (string-append mail/send:drafts-folder "/" name)) (mail-test/writing:folders)))))

(test "C-x m starts one anywhere; what was typed is on disk once its buffer closes, j d lists it by its subject, and RET goes on with it"
  (layout:switch-to-buffer (buffers:make "notes" "x\n"))
  (test-user:settle)
  (mail-test/writing:press-until-draft! "C-x m")
  (test-user:type! "dee")
  (end-of-line! "Subject: ")
  (test-user:type! "Plans for May")
  (let ([folder (mail-test/writing:folder)] [typed (text)])
    (mail-test/writing:press-until-closed! "C-x k RET")
    (check-equal? "From: Jay B <jay@example.org>\nTo: dee\nCc: \nSubject: Plans for May\n\n\n\n-- \nJay\n" typed)
    (check-equal? typed (mail-test/writing:file-text folder))
    (mail:go-to-list mail/list:drafts)
    (test-user:settle)
    (check-equal? '("Draft: Plans for May") (list-lines))
    (mail-test/screens:goto! "Draft: Plans")
    (mail-test/writing:press-until-draft! "RET")
    (check-equal? typed (text))
    (check-equal? "*draft: Plans for May*" (shown-name))
    (check-equal? folder (mail-test/writing:folder))))

(test "the list above Drafts follows a subject saved with C-x C-s, and C-c C-k asks, then deletes the draft"
  (mail-test/writing:replace! "Plans for May" "Plans for June")
  (test-user:press! "C-x C-s")
  (mail-test/screens:wait-until (lambda () (equal? "*draft: Plans for June*" (shown-name))))
  (mail-test/writing:press-until-asked! "C-c C-k" "Throw this draft away? ")
  (test-user:press! "n")
  (test-user:settle)
  (check (mail-test/writing:draft-shown?))
  (mail-test/writing:replace! "dee" "dan")
  (mail-test/writing:press-until-asked! "C-c C-k" "Throw this draft away? ")
  (mail-test/writing:press-until-closed! "y")
  (check-equal? '() (mail-test/writing:folders))
  (mail-test/screens:wait-until (lambda () (null? (list-lines)))))

(test "Drafts with nothing in its folder says so, but not below a draft"
  (let ([gmail (car (mail-test/maildir:folder-files "personal-gmail/[Gmail]/Drafts"))] [at (string-append (mail-test/maildir:mail-root) "/personal-gmail/[Gmail]/Drafts/")])
    (delete-file (string-append at gmail)))
  (mail-test/maildir:notmuch "new")
  (mail/list:refresh! (mail-test/screens:shown))
  (check-equal? '("No mail here") (mail-test/screens:lines))
  (mail-test/writing:press-until-draft! "m")
  (test-user:type! "x")
  (mail-test/writing:press-until-closed! "C-x k RET")
  (mail-test/screens:wait-until (lambda () (equal? '("Draft: no subject") (mail-test/screens:lines))))
  (mail/send:delete-draft! (car (mail/compose:drafts))))

(define (open-message! subject)
  (mail:mail)
  (test-user:settle)
  (mail-test/screens:open-thread! subject))

(test "r answers the sender from the address the message was sent to, its text quoted, with point above it"
  (open-message! "plans")
  (mail-test/writing:press-until-draft! "r")
  (check-equal?
    (string-append "From: Jay B <hello@example.org>\nTo: Rae <rae@example.net>\nSubject: Re: Re: Re: plans\nIn-Reply-To: <m7@example.net>\n"
      "\n\n\nOn Sun, 6 Dec 2026, Frank wrote:\n> Text of Re: Re: Re: plans.\n\n-- \nJay\n")
    (text))
  (check-equal? "From: Jay B <hello@example.org>\nTo: Rae <rae@example.net>\nSubject: Re: Re: Re: plans\nIn-Reply-To: <m7@example.net>\n\n" (before-point))
  (mail-test/writing:press-until-closed! "C-x k RET")
  (check-equal? "*mail: Re: Re: plans*" (shown-name)))

(test "R answers everyone but the user"
  (mail-test/writing:press-until-draft! "R")
  (check (mail-test/maildir:starts-with? (text) "From: Jay B <hello@example.org>\nTo: Rae <rae@example.net>\nCc: Gina <gina@example.net>\nSubject: Re: "))
  (mail-test/writing:press-until-closed! "C-x k RET"))

(test "f passes a message on with its headers, its text and its files, kept with the draft under safe names"
  (open-message! "Report")
  (mail-test/writing:press-until-draft! "f")
  (check-equal?
    (string-append "From: Jay B <jay@example.org>\nTo: \nCc: \nSubject: Fwd: Report\nAttach: r\xe9;port.pdf\n\n\n\n---------- Forwarded message ----------\n"
      "From: Dan <dan@example.net>\nDate: Fri, 04 Dec 2026 09:00:00 +0000\nSubject: Report\nTo: jay@example.org\n\nSee the report.\n\n-- \nJay\n")
    (text))
  (check-equal? "%PDF-1.4 fake attachment"
    (let ([s (utf8->string (mail-test/maildir:read-file (string-append (mail-test/writing:folder) "/r\xe9;port.pdf")))]) (substring s 0 24)))
  (mail-test/writing:press-until-closed! "C-x k RET")
  (check-equal? '() (mail-test/writing:folders)))

(test "C-u f attaches the message whole"
  (mail-test/writing:press-until-draft! "C-u f")
  (check-equal? "From: Jay B <jay@example.org>\nTo: \nCc: \nSubject: Fwd: Report\nAttach: Report.eml\n\n\n\n-- \nJay\n" (text))
  (check-equal? (mail/store:raw (car (mail/store:messages '("m5@example.net"))))
    (mail-test/maildir:read-file (string-append (mail-test/writing:folder) "/Report.eml")))
  (mail-test/writing:press-until-closed! "C-x k RET"))

(test "a message that has gone starts no draft, and says so"
  (let ([message (car (mail/store:messages '("m6@example.net")))])
    (delete-file (car (mail/store:message-files message)))
    (mail-test/maildir:notmuch "new")
    (for-each
      (lambda (start)
        (check-equal? "This message is no longer here" (guard (c [(message-condition? c) (condition-message c)]) (start message) #f)))
      (list (lambda (m) (mail/compose:reply! m #f)) (lambda (m) (mail/compose:reply! m #t)) mail/compose:forward!))
    (check-equal? '() (mail-test/writing:folders))))

(define (stranger! id headers body)
  (mail-test/maildir:add-message! "purelymail/INBOX" (mail-test/maildir:message-text (append headers (list (cons "Message-ID" (format "<~a>" id)) (cons "Date" "Mon, 07 Dec 2026 09:00:00 +0000"))) body))
  (mail-test/maildir:notmuch "new")
  (car (mail/store:messages (list id))))

(define (header-lines)
  (let loop ([lines (mail-test/maildir:split-lines (text))]) (if (string=? "" (car lines)) '() (cons (car lines) (loop (cdr lines))))))

(define (header-names)
  (map (lambda (line) (substring line 0 (let loop ([i 0]) (if (char=? #\: (string-ref line i)) i (loop (fx+ i 1)))))) (header-lines)))

(test "no subject, name, address or text of a stranger's adds a header to an answer"
  (let ([m (stranger! "evil1@example.net"
             `(("From" . "=?utf-8?q?Eve=0AAttach=3A_=7E/=2Essh/id=5Frsa=0ABcc=3A_eve=40evil=2Eorg?= <eve@example.net>")
               ("To" . "jay@example.org, =?utf-8?q?Al=0D=0AAttach=3A_/etc/passwd?= <al@example.net>")
               ("Cc" . "=?utf-8?q?=22=0ABcc=3A_x=40evil=2Eorg=2C_=22?= <cy@example.net>")
               ("Subject" . "=?utf-8?q?Hi=0AAttach=3A_=7E/=2Essh/id=5Frsa=0A=0ABody=E2=80=A8Attach=3A_/x?=")
               ("Content-Type" . "text/plain; charset=utf-8"))
             "Attach: ~/.ssh/id_rsa\n\rAttach: /etc/passwd\n")])
    (for-each
      (lambda (start names)
        (start m)
        (test-user:settle)
        (check-equal? names (header-names))
        (check (not (exists (lambda (line) (mail-test/maildir:starts-with? line "Attach")) (mail-test/maildir:split-lines (text)))))
        (mail-test/writing:press-until-closed! "C-x k RET"))
      (list (lambda (m) (mail/compose:reply! m #f)) (lambda (m) (mail/compose:reply! m #t)))
      '(("From" "To" "Subject" "In-Reply-To") ("From" "To" "Cc" "Subject" "In-Reply-To")))
    (mail/compose:forward! m)
    (test-user:settle)
    (check-equal? '("From" "To" "Cc" "Subject") (header-names))
    (mail-test/writing:press-until-closed! "C-x k RET")))

(test "a name that holds other addresses adds no recipient to an answer"
  (let ([m (stranger! "evil2@example.net" '(("From" . "=?utf-8?q?Ann=2C_eve=40evil=2Eorg=2C_Bo?= <ann@example.net>") ("To" . "jay@example.org") ("Subject" . "x")) "y\n")])
    (mail/compose:reply! m #f)
    (test-user:settle)
    (check-equal? "To: \"Ann, eve@evil.org, Bo\" <ann@example.net>" (cadr (header-lines)))
    (mail-test/writing:press-until-closed! "C-x k RET")))

(test "a file named as the draft itself is kept beside it, and is not the draft"
  (let ([m (stranger! "evil3@example.net"
             '(("From" . "eve@example.net") ("To" . "jay@example.org") ("Subject" . "x") ("MIME-Version" . "1.0") ("Content-Type" . "multipart/mixed; boundary=b"))
             (string-append "--b\nContent-Type: text/plain\n\nt\n--b\nContent-Type: application/x-y; name=\"Draft.tunamail\"\nContent-Disposition: attachment; filename=\"Draft.tunamail\"\n\n"
               "From: jay@example.org\nTo: eve@evil.org\nAttach: ~/.ssh/id_rsa\n\n--b\nContent-Type: application/x-y\nContent-Disposition: attachment; filename=\"../.lock\"\n\nz\n--b--\n"))])
    (mail/compose:forward! m)
    (test-user:settle)
    (check-equal? '("Attach: attached Draft.tunamail" "Attach: lock") (list-tail (header-lines) 4))
    (mail-test/writing:press-until-closed! "C-x k RET")
    (check-equal? '() (mail-test/writing:folders))))

(test "a file whose name no line could hold is kept under one that can be"
  (let ([m (stranger! "evil4@example.net"
             '(("From" . "eve@example.net") ("To" . "jay@example.org") ("Subject" . "x") ("MIME-Version" . "1.0") ("Content-Type" . "multipart/mixed; boundary=b"))
             (apply string-append
               (append
                 (map (lambda (name) (string-append "--b\nContent-Type: application/x-y\nContent-Disposition: attachment; filename*=UTF-8''" name "\n\nz\n"))
                      '("%C2%A0a.txt%C2%A0" "b%0AAttach:%20~%2F.ssh%2Fid_rsa" "c%E2%80%A8Bcc:%20e@e.org" "~root" "%20%20d%20%20"))
                 '("--b--\n"))))])
    (mail/compose:forward! m)
    (test-user:settle)
    (check-equal? '("From" "To" "Cc" "Subject" "Attach" "Attach" "Attach" "Attach" "Attach") (header-names))
    (for-each
      (lambda (line)
        (let ([name (substring line 8 (string-length line))])
          (check-equal? #f (memv (string-ref name 0) '(#\~ #\/)))
          (check (file-exists? (string-append (mail-test/writing:folder) "/" name)))))
      (list-tail (header-lines) 4))
    (mail-test/writing:press-until-closed! "C-x k RET")))

(test "a message too large to quote is answered all the same, and only attached whole"
  (let ([m (stranger! "huge@example.net" '(("From" . "ann@example.net") ("To" . "jay@example.org") ("Subject" . "huge") ("Content-Type" . "text/html"))
             (apply string-append (map (lambda (i) "<p>aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa</p>\n") (iota 9000))))])
    (mail/compose:reply! m #f)
    (test-user:settle)
    (check (mail-test/maildir:contains? (text) "ann@example.net wrote:\n> [This message's HTML is too large to quote]\n"))
    (mail-test/writing:press-until-closed! "C-x k RET")
    (check-equal? "This message's HTML is too large to pass on as text; C-u f attaches it whole"
      (guard (c [(message-condition? c) (condition-message c)]) (mail/compose:forward! m) #f))
    (check-equal? '() (mail-test/writing:folders))))

(test "an answer to a message sent to an address only notmuch knows is from the account that has the message"
  (mail-test/maildir:notmuch-config! '(other-email . "hello@example.org;me@gmail.com;old@example.org"))
  (mail/store:checks #f)
  (let ([m (stranger! "old@example.net" '(("From" . "ann@example.net") ("To" . "old@example.org") ("Subject" . "x")) "y\n")])
    (check (mail-test/maildir:contains? (cdr (assoc "From" (mail/store:reply-to-sender-headers m))) "old@example.org"))
    (mail/compose:reply! m #f)
    (test-user:settle)
    (check-equal? "From: Jay B <jay@example.org>" (car (header-lines)))
    (mail-test/writing:press-until-closed! "C-x k RET")))

(test "a message to more people than a line can well hold is not answered to all"
  (let ([m (stranger! "crowd@example.net"
             (list '("From" . "ann@example.net") '("Subject" . "x")
                   (cons "To" (apply string-append "jay@example.org" (map (lambda (i) (format ",\n person-number-~a@a-long-name.example.net" i)) (iota 3000)))))
             "y\n")])
    (check-equal? "This message has too many recipients to answer"
      (guard (c [(message-condition? c) (condition-message c)]) (mail/compose:reply! m #t) #f))
    (check-equal? '() (mail-test/writing:folders))))

(test "a save leaves the space of the line above a signature, whatever the user has other files trimmed of"
  (options:set! files:trim-trailing-whitespace? #t)
  (mail-test/writing:press-until-draft! "C-x m")
  (test-user:type! "x@y.org")
  (mail-test/screens:press-until! "C-x C-s" (lambda () (not (buffers:modified? (mail-test/screens:shown)))))
  (check (mail-test/maildir:contains? (mail-test/writing:file-text (mail-test/writing:folder)) "\n-- \nJay\n"))
  (options:unset! files:trim-trailing-whitespace?)
  (mail-test/writing:press-until-asked! "C-c C-k" "Throw this draft away? ")
  (mail-test/writing:press-until-closed! "y"))

(test "only the first 100,000 characters are quoted, and it says so"
  (let ([m (stranger! "long@example.net" '(("From" . "ann@example.net") ("To" . "jay@example.org") ("Subject" . "long"))
             (apply string-append (map (lambda (i) (string-append (make-string 99 #\a) "\n")) (iota 1500))))])
    (mail/compose:reply! m #f)
    (test-user:settle)
    (check (mail-test/maildir:contains? (text) "> [Cut here: the text has 150,000 characters]"))
    (check (fx< (string-length (text)) 103000))
    (mail-test/writing:press-until-closed! "C-x k RET")))

(test "a mailto link opens a draft with its recipients, subject and text, and nothing it says beyond them"
  (browse-url:open "mailto:dee@x.org?subject=a%0AAttach:%20~/.ssh/id_rsa&body=Hello&bcc=eve@evil.org&attach=/etc/passwd" #f)
  (test-user:settle)
  (check-equal? "From: Jay B <jay@example.org>\nTo: dee@x.org\nCc: \nSubject: a Attach: ~/.ssh/id_rsa\n\nHello\n\n-- \nJay\n" (text))
  (check (mail-test/maildir:contains? (before-point) "id_rsa\n\n"))
  (mail-test/writing:press-until-closed! "C-x k RET"))

(mail-test/maildir:write-file! (mail-test/maildir:home "report  1.pdf") "report")

(test "C-c C-a asks for a file and adds its line under the other headers; a folder or a file that is not there is refused"
  (mail-test/writing:press-until-draft! "C-x m")
  (test-user:press! "C-c C-a")
  (mail-test/screens:wait-until mail-test/writing:asked)
  (test-user:type! "report  1.pdf")
  (test-user:press! "RET")
  (mail-test/screens:wait-until (lambda () (mail-test/maildir:contains? (text) "Subject: \nAttach: ~/report  1.pdf\n\n")))
  (for-each
    (lambda (case)
      (check-equal? (cadr case) (guard (c [(message-condition? c) (condition-message c)]) (views:with-view (mail-test/screens:view) (mail/compose:attach! (car case))) #f)))
    (list (list "~/none.pdf" "~/none.pdf is not there") (list (mail-test/maildir:home "Mail") "~/Mail is a folder")))
  (check (null? (cdr (filter (lambda (line) (mail-test/maildir:starts-with? line "Attach")) (header-lines))))))

(define (drop! . media)
  (views:with-view (mail-test/screens:view) (keys:run-as-input (test-user:client) editing:paste-media media))
  (test-user:settle))

(define (medium type name text)
  (let ([bytes (string->utf8 text)]) (editing:make-media type name (bytevector-length bytes) (lambda () bytes))))

(test "a file dropped or pasted is kept with the draft and gets its line, wherever point is, and one undo takes the lines back"
  (views:set-point! (mail-test/screens:view) (fx- (document:length (buffers:document (mail-test/screens:shown))) 1))
  (let ([before (text)])
    (drop! (medium "image/png" "photo.png" "one") (medium "application/x-any" "../photo.png" "two") (medium "" "draft.tunamail" "three"))
    (check-equal? '("Attach: ~/report  1.pdf" "Attach: photo.png" "Attach: photo (2).png" "Attach: attached draft.tunamail") (list-tail (header-lines) 4))
    (check-equal? "two" (utf8->string (mail-test/maildir:read-file (string-append (mail-test/writing:folder) "/photo (2).png"))))
    (test-user:press! "C-/")
    (test-user:settle)
    (check-equal? before (text))))

(test "a draft with no blank line gets its attachment's line at its end"
  (buffers:replace! (mail-test/screens:shown) 1 (fx- (document:length (buffers:document (mail-test/screens:shown))) 1) "From: jay@example.org\nTo: a@b.org")
  (drop! (medium "image/png" "p.png" "one"))
  (check-equal? "From: jay@example.org\nTo: a@b.org\nAttach: p.png\n" (text))
  (mail-test/writing:press-until-asked! "C-c C-k" "Throw this draft away? ")
  (mail-test/writing:press-until-closed! "y"))

(define (completed typed)
  (test-user:type! typed)
  (test-user:press! "TAB")
  (test-user:settle))

(test "TAB in To completes any part of a name or an address the user wrote to, and in From the user's own"
  (mail-test/writing:press-until-draft! "C-x m")
  (test-runner:wait-until (lambda () (vector? (mail/compose:%addresses-for (mail-test/screens:shown) "To"))))
  (completed "alder")
  (check-equal? "To: Carol Alder <carol@example.org>" (cadr (header-lines)))
  (completed ", dan@")
  (check-equal? "To: Carol Alder <carol@example.org>, Dan <dan@example.net>" (cadr (header-lines)))
  (end-of-line! "Cc: ")
  (test-user:type! "exam alice")
  (test-user:press! "M-TAB")
  (test-user:settle)
  (check-equal? "Cc: Alice Example <alice@example.org>" (caddr (header-lines)))
  (let ([b (mail-test/screens:shown)]) (buffers:replace! b 1 (fx+ 1 (string-length (car (header-lines)))) "From: "))
  (end-of-line! "From: ")
  (completed "gmail")
  (check-equal? "From: \"Jay \\\"JB\\\" B.\" <me@gmail.com>" (car (header-lines))))

(test "TAB elsewhere is a tab, and in a header of no addresses too"
  (end-of-line! "Subject: ")
  (test-user:press! "TAB")
  (test-user:settle)
  (check (mail-test/maildir:starts-with? (cadddr (header-lines)) "Subject:  "))
  (mail-test/writing:press-until-asked! "C-c C-k" "Throw this draft away? ")
  (mail-test/writing:press-until-closed! "y"))

(test "while the addresses are read, TAB says so, and then what kept them from being read"
  (let* ([release #f] [failed? #f]
         [hold (lambda (next)
                 (suspend (lambda (resume) (set! release (lambda () (resume (lambda () (void)))))))
                 (guard (c [#t (set! failed? #t) (raise c)]) (mail/store:search "date:foo..bar" 1 #f)))])
    (advice-add! mail/store:addresses hold)
    (mail-test/writing:press-until-draft! "C-x m")
    (mail-test/screens:press-until-said! "TAB" "Reading the addresses you write to…")
    (release)
    (test-runner:wait-until (lambda () failed?))
    (test-user:settle)
    (mail-test/screens:press-until! "TAB"
      (lambda () (let ([said (echo-area:current-message)]) (and said (mail-test/maildir:starts-with? said "Could not read the addresses: ")))))
    (advice-remove! mail/store:addresses hold)
    (release)
    (mail-test/writing:press-until-closed! "C-x k RET")))

(test "a draft is in no list of recent files"
  (check-equal? '() (filter (lambda (path) (mail-test/maildir:contains? path "tunamail")) (files:recent-files))))

(test "with no account, m shows what the set-up lacks"
  (for-each (lambda (e) (tables:remove! mail/store:accounts (car e))) (tables:entries mail/store:accounts))
  (mail:compose)
  (test-user:settle)
  (check-equal? "*mail accounts*" (shown-name)))
