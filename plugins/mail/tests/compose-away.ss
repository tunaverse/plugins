#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-user) (test-runner) (buffers) (document) (views) (files) (options) (tables) (echo-area)
        (mail) (mail store) (mail sync) (mail send) (mail list) (mail view) (mail compose) (mail-test maildir) (mail-test screens) (mail-test writing))

(mail-test/maildir:require-programs! '("notmuch" "python3"))
(mail-test/maildir:sample!)
(mail-test/maildir:stub-msmtp! "--file=/none")
(mail-test/writing:use-accounts!)
(options:set! mail/sync:command #f)

(define text mail-test/writing:text)

(define (drafts-list!)
  (mail:go-to-list mail/list:drafts)
  (test-user:settle))

(define (saved-drafts) (map path-last (mail-test/maildir:folder-files "purelymail/Drafts")))

(define (id-of file) (let ([id (mail/store:header-value (mail-test/maildir:read-file (string-append (mail-test/maildir:mail-root) "/purelymail/Drafts/cur/" file)) "Message-ID")]) (substring id 1 (fx- (string-length id) 1))))

(define full-text
  (string-append "From: Jay B <hello@example.org>\nTo: \"Park, Dee\" <dee@x.org>, ann@y.org\nCc: cy@z.org\nBcc: hid@z.org\nSubject: Re: Pl\xe4;ne\nIn-Reply-To: <m3@example.se>\n"
    "Attach: photo.png\n\nHall\xf6;chen,\n\n> quoted\n\n-- \nJay\n"))

(define (write-draft! contents)
  (mail:compose)
  (test-user:settle)
  (let ([b (mail-test/screens:shown)])
    (buffers:replace! b 1 (fx- (document:length (buffers:document b)) 1) contents)
    (mail-test/writing:folder)))

(define (write-full!)
  (let ([folder (write-draft! full-text)])
    (mail-test/maildir:write-file! (string-append folder "/photo.png") "not a picture")
    (test-user:settle)
    folder))

(drafts-list!)

(test "C-c C-p moves the draft to its account's Drafts folder, marked a draft and read, and leaves nothing here"
  (let ([folder (write-full!)])
    (mail-test/screens:press-until-said! "C-c C-p" "Moved the draft to Drafts")
    (check-equal? '(() #f) (list (mail-test/writing:folders) (mail-test/writing:draft-shown?)))
    (check-equal? 1 (length (saved-drafts)))
    (check (mail-test/maildir:contains? (car (saved-drafts)) ":2,DS"))
    (check-equal? '("draft") (filter (lambda (tag) (not (string=? tag "attachment"))) (mail-test/maildir:message-tags (id-of (car (saved-drafts))))))
    (check-equal? #f (mail-test/maildir:contains? (id-of (car (saved-drafts))) (path-last folder)))
    (mail-test/screens:wait-until (lambda () (member "Jay B, Bj\xf6;rn Pl\xe4;ne" (mail-test/screens:lines))))))

(test "RET in Drafts brings it back as it was, a file to edit, and the folder no longer holds it"
  (mail-test/screens:goto! "Pl\xe4;ne")
  (mail-test/writing:press-until-draft! "RET")
  (check-equal? full-text (text))
  (check-equal? "not a picture" (utf8->string (mail-test/maildir:read-file (string-append (mail-test/writing:folder) "/photo.png"))))
  (mail-test/screens:wait-until (lambda () (null? (saved-drafts))))
  (mail-test/writing:press-until-closed! "C-x k RET")
  (check-equal? 1 (length (mail-test/writing:folders))))

(define (check-kept)
  (check-equal? (list full-text #f '() 1) (list (text) (buffers:read-only? (mail-test/screens:shown)) (saved-drafts) (length (mail-test/writing:folders)))))

(test "a draft that cannot be put away stays as it was, and is not lost: a missing folder, an address, a full disk"
  (mail/compose:visit! (car (mail/compose:drafts)))
  (test-user:settle)
  (let ([drafts (string-append (mail-test/maildir:mail-root) "/purelymail/Drafts")])
    (rename-file drafts (string-append drafts "x"))
    (check-equal? "the folder ~/Mail/purelymail/Drafts is missing" (mail-test/screens:refused-by "C-c C-p"))
    (rename-file (string-append drafts "x") drafts))
  (check-kept)
  (mail-test/writing:replace! "ann@y.org" "ann")
  (check-equal? "Not an address: ann" (mail-test/screens:refused-by "C-c C-p"))
  (mail-test/writing:replace! ">, ann" ">, ann@y.org")
  (check-kept)
  (let ([full (lambda (next . arguments) (error 'test "no room"))])
    (advice-add! mail/store:insert! full)
    (eval-test/caught-reports:awaited 1 (lambda () (test-user:press! "C-c C-p")))
    (mail-test/screens:wait-until (lambda () (equal? "no room" (echo-area:current-message))))
    (advice-remove! mail/store:insert! full))
  (check-kept))

(test "a draft with no recipient yet can be put away"
  (mail-test/writing:replace! "\"Park, Dee\" <dee@x.org>, ann@y.org\nCc: cy@z.org\nBcc: hid@z.org" "\nCc: ")
  (mail-test/writing:press-until-closed! "C-c C-p")
  (mail-test/screens:wait-until (lambda () (null? (mail-test/writing:folders))))
  (check-equal? 1 (length (saved-drafts))))

(define (phone-draft! id headers body)
  (mail-test/maildir:add-message! "purelymail/Drafts"
    (mail-test/maildir:message-text (append headers (list (cons "Message-ID" (format "<~a>" id)) (cons "Date" "Mon, 07 Dec 2026 09:00:00 +0000"))) body) "DS")
  (mail-test/maildir:notmuch "new")
  (mail/list:refresh! (mail/list:show! "drafts" (mail/list:saved-search-query mail/list:drafts) #f))
  (test-user:settle))

(test "e in a thread goes on with a draft begun elsewhere, its HTML as text, and with what Tuna does not send as a line that says so"
  (phone-draft! "phone@x.org"
    '(("From" . "Jay <jay@example.org>") ("To" . "bob@x.org") ("Subject" . "From the phone") ("Reply-To" . "other@x.org") ("Content-Type" . "text/html"))
    "<p>One</p><p>Two <b>bold</b></p>")
  (mail-test/screens:goto! "From the phone")
  (mail-test/screens:press-until! "C-o" (lambda () (exists (lambda (b) (string=? (buffers:name b) "*mail: From the phone*")) (buffers:all))))
  (mail-test/writing:press-until-draft! "o e")
  (check-equal? "From: Jay <jay@example.org>\nTo: bob@x.org\nCc: \nReply-To: other@x.org\nSubject: From the phone\n\nOne\n\nTwo bold\n" (text))
  (mail-test/screens:wait-until (lambda () (fx= 1 (length (saved-drafts)))))
  (check (mail-test/maildir:contains? (mail-test/screens:refused-by "C-c C-p") "Tuna sends no header Reply-To"))
  (mail-test/writing:press-until-asked! "C-c C-k" "Throw this draft away? ")
  (mail-test/writing:press-until-closed! "y"))

(test "e on a message that is no draft says so"
  (mail:mail)
  (test-user:settle)
  (mail-test/screens:open-thread! "Report")
  (check-equal? "This message is no draft" (mail-test/screens:refused-by "e")))

(test "when the copy in Drafts cannot be deleted, the draft is in both places"
  (phone-draft! "both@x.org" '(("From" . "Jay <jay@example.org>") ("To" . "bob@x.org") ("Subject" . "Both")) "x\n")
  (let ([fail (lambda (next . arguments) (error 'test "no permission"))] [before (length (saved-drafts))])
    (advice-add! mail/store:remove-from-folder! fail)
    (mail-test/screens:goto! "Both")
    (check-equal? "no permission" (mail-test/screens:refused-by "RET"))
    (advice-remove! mail/store:remove-from-folder! fail)
    (check-equal? (list before 1) (list (length (saved-drafts)) (length (mail-test/writing:folders))))))

(test "a thread with two drafts opens as a thread, and each is one e away"
  (for-each (lambda (d) (mail/send:delete-draft! d)) (mail/compose:drafts))
  (phone-draft! "two1@x.org" '(("From" . "jay@example.org") ("To" . "b@x.org") ("Subject" . "Two drafts")) "one\n")
  (phone-draft! "two2@x.org" '(("From" . "jay@example.org") ("To" . "b@x.org") ("Subject" . "Two drafts") ("In-Reply-To" . "<two1@x.org>") ("References" . "<two1@x.org>")) "two\n")
  (mail-test/screens:goto! "Two drafts")
  (mail-test/screens:press-until! "RET" mail-test/screens:thread?)
  (check-equal? 2 (length (mail-test/screens:message-texts))))

(test "the list of drafts opens with point on the draft written last, 100 of them listed, and a last line says where the older ones are"
  (buffers:kill! (mail/list:open-buffer mail/list:drafts))
  (for-each (lambda (i) (mail-test/maildir:write-file! (format "~a/d~a/draft.tunamail" mail/send:drafts-folder i) (format "Subject: N~a\n\n" i))) (iota 103))
  (mail-test/maildir:run! "touch" "-d" "2020-01-01" (string-append mail/send:drafts-folder "/d7/draft.tunamail"))
  (drafts-list!)
  (let ([lines (mail-test/screens:lines)])
    (check-equal? (car lines) (mail-test/screens:line-at-point))
    (check-equal? "3 older drafts are in ~/.local/share/tuna/mail/drafts" (list-ref lines 100))
    (check-equal? #f (member "Draft: N7" lines)))
  (for-each mail/send:delete-draft! (mail/compose:drafts)))
