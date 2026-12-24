#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (buffers) (views) (layout) (options) (ask) (files) (echo-area)
        (mail) (mail store) (mail sync) (mail list) (mail view) (mail-test maildir) (mail-test corpus) (mail-test screens))

(mail-test/maildir:require-programs! '("notmuch" "python3"))
(mail-test/corpus:make!)
(options:set! mail/sync:command #f)

(define all (mail/list:show! "everything" "*" #t))

(define (open! id)
  (mail/view:show! (car (mail/store:search (format "id:~a" id) 1 #t)) all (lambda (b) (layout:switch-to-buffer b) (mail-test/screens:view)))
  (test-user:settle))

(define downloads (mail-test/maildir:home "Downloads"))
(mail-test/maildir:run! "mkdir" "-p" downloads)

(define asked '())
(define answer (lambda (folder name) (string-append folder (or name ""))))

(options:set! ask:file-name-reader
  (case-lambda
    [(question folder) (set! asked (list question folder #f)) (answer folder #f)]
    [(question folder name) (set! asked (list question folder name)) (answer folder name)]))

(define (answer! proc) (set! answer proc))

(define (saved name) (mail-test/maildir:read-file (string-append downloads "/" name)))

(define (press-button! name keys)
  (let ([button (mail-test/screens:position-of (mail-test/screens:shown) name)])
    (views:set-point! (mail-test/screens:view) button)
    (echo-area:message! "")
    (mail-test/screens:press-until! keys (lambda () (not (string=? "" (or (echo-area:current-message) "")))))
    (echo-area:current-message)))

(define (part-named name)
  (let ([message (mail/view:message-at (mail-test/screens:view))])
    (let search ([parts (mail/store:message-parts message)])
      (exists (lambda (p) (if (equal? name (mail/store:part-file-name p)) p (search (mail/store:part-children p)))) parts))))

(test "RET on an attachment asks where, with its name filled in, and saves its bytes"
  (open! "attach-1@corpus.example")
  (check-equal? "Saved ~/Downloads/floor plan.png" (press-button! "floor plan.png" "RET"))
  (check-equal? (list "Save floor plan.png to: " (string-append downloads "/") "floor plan.png") asked)
  (check-equal? (string->utf8 "PNG") (let ([b (saved "floor plan.png")]) (u8-list->bytevector (list (bytevector-u8-ref b 1) (bytevector-u8-ref b 2) (bytevector-u8-ref b 3)))))
  (check-equal? #t (equal? (saved "floor plan.png") (mail/store:part-bytes (mail/view:message-at (mail-test/screens:view)) (part-named "floor plan.png")))))

(test "a click on it does the same, and a file that is there is never replaced"
  (echo-area:message! "")
  (test-user:click! (mail-test/screens:view) (fx+ 1 (mail-test/screens:position-of (mail-test/screens:shown) "floor plan.png")))
  (mail-test/screens:wait-until (lambda () (equal? "Saved ~/Downloads/floor plan (2).png" (echo-area:current-message))))
  (check-equal? #t (equal? (saved "floor plan.png") (saved "floor plan (2).png"))))

(test "another name or folder can be given, and the folder given is offered next"
  (mail-test/maildir:run! "mkdir" "-p" (mail-test/maildir:home "plans"))
  (answer! (lambda (folder name) "~/plans/the plan.pdf"))
  (check-equal? "Saved ~/plans/the plan.pdf" (press-button! "Contract 2027" "RET"))
  (answer! (lambda (folder name) "~/plans"))
  (check-equal? "Saved ~/plans/sources.zip" (press-button! "sources.zip" "RET"))
  (check-equal? (string-append (mail-test/maildir:home "plans") "/") (cadr asked)))

(test "w asks one folder and saves every attachment in it"
  (answer! (lambda (folder name) downloads))
  (mail-test/screens:press-until-said! "w" "Saved 3 attachments in ~/Downloads")
  (check-equal? (list "Save 3 attachments in folder: " (string-append (mail-test/maildir:home "plans") "/") #f) asked)
  (check-equal? '("Contract 2027 (final) v3.pdf" "floor plan (2).png" "floor plan (3).png" "floor plan.png" "sources.zip")
    (list-sort string<? (directory-list downloads))))

(test "a name that would leave the folder, hide its kind or start a hidden file is made safe"
  (open! "attach-names@corpus.example")
  (mail-test/screens:press-until! "w" (lambda () (equal? "Saved 3 attachments in ~/Downloads" (echo-area:current-message))))
  (check-equal? #f (file-exists? (mail-test/maildir:home ".bashrc")))
  (check-equal? #t (file-exists? (string-append downloads "/invoice.pdfgpj.exe")))
  (check-equal? #t (file-exists? (string-append downloads "/Résumé – 履歴書.txt")))
  (check-equal? '() (filter (lambda (name) (char=? (string-ref name 0) #\.)) (directory-list downloads)))
  (check (exists (lambda (e) (mail-test/maildir:contains? (test-user:element-text e) "invoice.pdfgpj.exe")) (mail-test/screens:elements "ui-button"))))

(test "a message with no attachments says so, and one of a single one counts it"
  (open! "html-only@corpus.example")
  (check (mail-test/maildir:contains? (mail-test/screens:refused-by "w") "This message has no attachments"))
  (open! "receipt-1@corpus.example")
  (mail-test/screens:press-until-said! "w" "Saved 1 attachment in ~/Downloads"))

(test "w saves the pictures that stand in the text, one without a name by its type"
  (open! "inline-1@corpus.example")
  (check-equal? '() (mail-test/screens:elements "ui-button"))
  (mail-test/screens:press-until-said! "w" "Saved 2 attachments in ~/Downloads")
  (check-equal? #t (equal? (saved "before.png") (mail/store:part-bytes (mail/view:message-at (mail-test/screens:view)) (part-named "before.png"))))
  (check-equal? #t (file-exists? (string-append downloads "/after.png")))
  (mail-test/maildir:add-message! "work/Inbox"
    (string-append "From: a@x.example\nSubject: nameless\nMessage-ID: <nameless>\nDate: Tue, 01 Dec 2026 09:00:00 +0000\nMIME-Version: 1.0\n"
      "Content-Type: multipart/related; boundary=b\n\n--b\nContent-Type: text/html\n\n<p>see <img src='cid:p'></p>\n--b\nContent-Type: image/svg+xml\nContent-ID: <p>\n\n<svg/>\n--b--\n")
    "S")
  (mail/store:index!)
  (open! "nameless")
  (mail-test/screens:press-until-said! "w" "Saved 1 attachment in ~/Downloads")
  (check-equal? #t (file-exists? (string-append downloads "/picture.svg"))))

(define (refusal keys) (let ([said (mail-test/screens:refused-by keys)]) (test-user:settle) said))

(test "a folder that is not there, or may not be written in, is said, and nothing is left"
  (open! "attach-1@corpus.example")
  (answer! (lambda (folder name) "~/nowhere/"))
  (check (mail-test/maildir:contains? (refusal "w") "~/nowhere/ is no folder"))
  (mail-test/screens:goto! "sources.zip")
  (check (mail-test/maildir:contains? (refusal "RET") "~/nowhere/ is no folder"))
  (let ([locked (mail-test/maildir:home "locked")])
    (mail-test/maildir:run! "mkdir" "-p" locked)
    (mail-test/maildir:run! "chmod" "555" locked)
    (answer! (lambda (folder name) (string-append locked "/x.zip")))
    (check (mail-test/maildir:contains? (string-downcase (refusal "RET")) "permission denied"))
    (check-equal? '() (directory-list locked))
    (mail-test/maildir:run! "chmod" "755" locked)))

(test "C-g at the question saves nothing"
  (let ([before (directory-list downloads)] [asking? #f])
    (answer! (lambda (folder name) (suspend (lambda (resume) (set! asking? #t)))))
    (test-user:press! "RET")
    (test-runner:wait-until (lambda () asking?))
    (test-user:press! "C-g")
    (test-user:settle)
    (check-equal? before (directory-list downloads))))

(test "an attachment past 100 MB is refused before anything is asked"
  (let* ([message (mail/view:message-at (mail-test/screens:view))])
    (define (huge next part) 130000000)
    (set! asked '())
    (advice-add! mail/store:part-size huge)
    (check (mail-test/maildir:contains? (refusal "w") "is 130 MB, and Tuna saves up to 100 MB"))
    (advice-remove! mail/store:part-size huge)
    (check-equal? '() asked)))

(test "Save it writes the message whole where it was too large to read"
  (open! "plain@odd.example")
  (answer! (lambda (folder name) (string-append downloads "/" name)))
  (check-equal? "Saved ~/Downloads/heavy.eml" (press-button! "Too large to show" "RET"))
  (check (fx> (bytevector-length (saved "heavy.eml")) 11000000)))

(define (repeat n s) (apply string-append (map (lambda (i) s) (iota n))))

(test "Save it writes the HTML that is not shown, and the plain text that was cut"
  (let ([html (repeat 100001 "<p>ab")] [text (string-append (repeat 100000 "123456789\n") "the end\n")]
        [add! (lambda (id type body)
                (mail-test/maildir:add-message! "work/Inbox"
                  (string-append "From: a@x.example\nTo: robin@work.example\nSubject: " id "\nMessage-ID: <" id ">\nDate: Tue, 01 Dec 2026 09:00:00 +0000\n"
                    "MIME-Version: 1.0\nContent-Type: " type "\n\n" body)
                  "S"))])
    (add! "page" "text/html" html)
    (add! "text" "text/plain" text)
    (mail/store:index!)
    (open! "page")
    (check-equal? "Saved ~/Downloads/message.html" (press-button! "too large to show" "RET"))
    (check-equal? html (utf8->string (saved "message.html")))
    (open! "text")
    (check-equal? "Saved ~/Downloads/message.txt" (press-button! "The rest is" "RET"))
    (check-equal? #t (equal? text (utf8->string (saved "message.txt"))))
    (mail-test/screens:press-until-shown! "V" "*mail as sent: text*")
    (mail-test/screens:goto! "Save it")
    (mail-test/screens:press-until-said! "RET" "Saved ~/Downloads/text.eml")
    (check (fx> (bytevector-length (saved "text.eml")) 1000000))
    (mail-test/screens:press-until-shown! "q" "*mail: text*")))

(test "a key pressed on a message that is gone says so"
  (define (hold-changes next) (void))
  (advice-add! mail/store:changed hold-changes)
  (let ([path (car (mail-test/maildir:split-lines (mail-test/maildir:notmuch "search" "--output=files" "id:text")))])
    (mail-test/screens:goto! "The rest is")
    (delete-file path)
    (mail-test/maildir:notmuch "new")
    (for-each (lambda (key) (check (mail-test/maildir:contains? (refusal key) "This message is no longer here"))) '("V" "RET"))
    (advice-remove! mail/store:changed hold-changes)))
