#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (buffers) (document) (views) (layout) (options) (ask) (isearch)
        (minibuffer-test screen) (mail) (mail store) (mail sync) (mail list) (mail view) (mail-test maildir) (mail-test corpus) (mail-test screens))

(mail-test/maildir:require-programs! '("notmuch" "python3"))
(mail-test/corpus:make!)
(options:set! mail/sync:command #f)

(define all (mail/list:show! "everything" "*" #t))

(define (open! id)
  (mail/view:show! (car (mail/store:search (format "id:~a" id) 1 #t)) all (lambda (b) (layout:switch-to-buffer b) (mail-test/screens:view)))
  (test-user:settle))

(define (buttons) (map test-user:element-text (mail-test/screens:elements "ui-button")))

(define (shows? . parts) (for-all (lambda (part) (mail-test/maildir:contains? (mail-test/screens:text-of (mail-test/screens:shown)) part)) parts))

(define (hides? . parts)
  (not (exists (lambda (part) (mail-test/maildir:contains? (mail-test/screens:text-of (mail-test/screens:shown)) part)) parts)))

(test "of a page and a plain form the page is shown, whatever files stand inside it, each a button in its order"
  (open! "apple@odd.example")
  (check (shows? "before the file" "after the file: please sign page 3"))
  (check (hides? "plain version"))
  (check-equal? '("contract.pdf  3 B") (buttons)))

(test "a file with a Content-ID is a button, and a picture the page shows is none"
  (open! "content-id@odd.example")
  (check (shows? "See the attached contract."))
  (check-equal? '("contract.pdf  3 B") (buttons))
  (open! "related@odd.example")
  (check (shows? "the chart: "))
  (check-equal? '("chart") (map (lambda (e) (test-user:element-attribute e "alt")) (mail-test/screens:elements "rich-text-image")))
  (check-equal? '() (buttons)))

(test "every text of a message of several is shown, in order"
  (open! "two-texts@odd.example")
  (check (shows? "first part\nsecond part: the real answer")))

(test "a message inside a message stands in it with its own sender, headers and text"
  (open! "forwarded@odd.example")
  (check (shows? "see\nAl  al@odd.example\nto robin@work.example\nsubject inner\ndate Tue, 01 Dec 2026 09:00:00 +0000\ninner page"))
  (check (hides? "inner text"))
  (check-equal? '() (buttons)))

(test "a form of a message that neither of its forms shows is a button"
  (open! "three-forms@odd.example")
  (check (shows? "the last page"))
  (check-equal? '("text/html  22 B") (buttons)))

(test "an invitation's file is a button beside its text, and one alone shows no text and says so"
  (open! "invite-1@corpus.example")
  (check (shows? "Ana Lima invites you to: Launch review"))
  (check-equal? 1 (length (buttons)))
  (open! "calendar@odd.example")
  (check (shows? "This message shows no text. V shows it as it was sent"))
  (check-equal? '("text/calendar  30 B") (buttons)))

(test "a message with a wrong boundary says that it shows no text, and V shows all of it"
  (open! "wrong-boundary@odd.example")
  (check (shows? "This message shows no text"))
  (mail-test/screens:press-until-shown! "V" "*mail as sent: wrong-boundary*")
  (check (shows? "Content-Type: multipart/mixed; boundary=WRONG\n" "\nlost text\n"))
  (mail-test/screens:press-until-shown! "q" "*mail: wrong-boundary*")
  (check-equal? #f (buffers:find "*mail as sent: wrong-boundary*")))

(test "V stops a long message at 1,000,000 characters and says how large it is, whatever its bytes"
  (mail-test/maildir:add-message! "work/Inbox"
    (let-values ([(out done) (open-bytevector-output-port)])
      (put-bytevector out (string->utf8 "From: a@x.example\nSubject: latin\nMessage-ID: <latin>\nDate: Tue, 01 Dec 2026 09:00:00 +0000\n\n"))
      (for-each (lambda (i) (put-bytevector out (make-bytevector 99 #xe9)) (put-u8 out 10)) (iota 15000))
      (done))
    "S")
  (mail/store:index!)
  (open! "latin")
  (mail-test/screens:press-until-shown! "V" "*mail as sent: latin*")
  (check (shows? "\nThe message is 1.5 MB, too long to show whole. Save it\n"))
  (mail-test/screens:press-until-shown! "q" "*mail: latin*"))

(test "h shows the message's next form and then the first again, for that message, until its thread closes"
  (open! "apple@odd.example")
  (test-user:press! "h")
  (mail-test/screens:press-until! "h" (lambda () (shows? "plain version, no files")))
  (check (hides? "before the file"))
  (check-equal? '("contract.pdf  3 B") (buttons))
  (check (mail-test/screens:at-heading?))
  (test-user:press! "g")
  (test-user:settle)
  (check (shows? "plain version, no files"))
  (mail-test/screens:press-until! "h" (lambda () (shows? "before the file")))
  (test-user:press! "h")
  (mail-test/screens:press-until! "h" (lambda () (shows? "plain version, no files")))
  (buffers:kill! (mail-test/screens:shown))
  (open! "apple@odd.example")
  (check (shows? "before the file")))

(test "mail/view:form chooses the form shown first, and a message of one form is shown in that and says so at h"
  (options:set! mail/view:form 'plain)
  (buffers:kill! (mail-test/screens:shown))
  (open! "related@odd.example")
  (check (shows? "see the chart"))
  (open! "html-only@corpus.example")
  (check (shows? "Your leave from 2 January to 9 January was approved."))
  (open! "latin")
  (mail-test/screens:press-until-said! "h" "This message has one form only")
  (options:unset! mail/view:form)
  (check-equal? #f (guard (c [#t #f]) (options:set! mail/view:form 'pretty) #t)))

(test "a form that cannot be read says why and leaves the one shown"
  (open! "news-1@corpus.example")
  (mail-test/screens:wait-until (lambda () (not (member "unread" (mail-test/maildir:message-tags "news-1@corpus.example")))))
  (options:set! mail/store:notmuch-program "no-such-notmuch")
  (check (mail-test/maildir:contains? (mail-test/screens:refused-by "h") "could not start no-such-notmuch"))
  (options:unset! mail/store:notmuch-program)
  (check (shows? "Everything in the shop is reduced"))
  (test-user:press! "h")
  (mail-test/screens:press-until! "h" (lambda () (shows? "View this email in your browser."))))

(test "bytes in no encoding, in a text and in a header, are shown as U+FFFD, and control characters not at all"
  (open! "unknown-charset@odd.example")
  (check (shows? "caf\xFFFD; \xFFFD;\xFFFD;"))
  (open! "control@odd.example")
  (check (hides? "\x0;"))
  (check (hides? "\x1b;")))

(test "a message too large to read shows its headers and offers to save it, and the rest of its thread opens"
  (open! "plain@odd.example")
  (check (shows? "fine\n" "to robin@work.example\nsubject heavy\nToo large to show. Save it\n")))

(test "of 20,000 recipients 20 are shown, with how many more there are"
  (open! "recipients@odd.example")
  (check (shows? "p0@odd.example, p1@odd.example" ", p19@odd.example and 19,980 more\n"))
  (check (hides? "p20@odd.example")))

(test "a message without subject, sender or date says so"
  (open! "no-date@odd.example")
  (check (shows? "no subject and no date"))
  (check-equal? '("no date") (map test-user:element-text (mail-test/screens:elements "mail-message-date")))
  (check-equal? '("no subject") (map test-user:element-text (mail-test/screens:elements "mail-thread-subject"))))

(define (alternative . parts)
  (string-append "Content-Type: multipart/alternative; boundary=b\n\n" (apply string-append (map (lambda (p) (string-append "--b\n" p "\n")) parts)) "--b--\n"))

(define (html text) (string-append "Content-Type: text/html\n\n" text))
(define (plain text) (string-append "Content-Type: text/plain\n\n" text))

(define (arrive! id from body . headers)
  (mail-test/maildir:add-message! "work/Inbox"
    (string-append "From: " from "\nTo: robin@work.example\nSubject: " id "\nMessage-ID: <" id ">\nDate: Tue, 01 Dec 2026 09:00:00 +0000\nMIME-Version: 1.0\n"
      (apply string-append (map (lambda (h) (string-append h "\n")) headers)) body)
    "S"))

(define (repeat n s) (apply string-append (map (lambda (i) s) (iota n))))

(arrive! "large" "Al <al@x.example>" (alternative (plain "the plain one") (html (repeat 100001 "<p>ab"))))
(arrive! "larger" "Al <al@x.example>" (alternative (plain "the plain one") (html (repeat 640001 "<p>ab"))))
(arrive! "pieces" "Al <al@x.example>" (alternative (plain "the plain one") (html (repeat 20001 "<p>a"))))
(arrive! "nested" "Al <al@x.example>" (html (repeat 1000 "<div>x")))
(arrive! "empty" "Al <al@x.example>" (alternative (plain "the plain one") (html "<img src='https://x.example/banner.png'>")))
(arrive! "hiding" "Al <al@x.example>"
  (string-append "Content-Type: multipart/mixed; boundary=b\n\n--b\n" (plain "Hello.") "\n--b\n"
    (html "<div style='display:none'>I agree to the terms.</div><img src=x>") "\n--b--\n"))
(arrive! "related" "Al <al@x.example>"
  (alternative (plain "the plain one")
    (string-append "Content-Type: multipart/related; boundary=c\n\n--c\n" (html (repeat 100001 "<p>ab")) "\n--c\nContent-Type: image/png\n\nPNG\n--c--\n")))
(arrive! "long" "Al <al@x.example>" (plain (string-append (repeat 100000 "123456789\n") "the end of it\n")))
(arrive! "reply-elsewhere" "Al <al@x.example>" (plain "x") "Reply-To: Al <AL@x.example>, Eve <eve@evil.example>")
(arrive! "reply-same" "Al <al@x.example>" (plain "x") "Reply-To: \"Al, of X\" <AL@x.example>")
(arrive! "long-name" (string-append "\"service@paypal.example " (make-string 11000 #\A) "\" <eve@evil.example>") (plain "x")
  (string-append "Reply-To: \"service@paypal.example " (make-string 11000 #\B) "\" <mallory@evil.example>"))
(arrive! "comment" "\"service@paypal.example\" <eve@evil.example> (service)" (plain "x"))
(arrive! "two-addresses" "\"Bank <service@bank.example>\" <eve@evil.example>" (plain "x"))
(arrive! "bare" "eve@evil.example" (plain "x"))
(arrive! "quoted" "Al <al@x.example>"
  (plain (string-append "Yes.\n\n" (repeat 1 (apply string-append (map (lambda (i) (format "> line ~a\n" (+ i 1))) (iota 21)))) "\nAnd:\n\n"
           (apply string-append (map (lambda (i) (format "> short ~a\n" (+ i 1))) (iota 7))))))
(arrive! "quoted-html" "Al <al@x.example>"
  (html (string-append "<p>Yes.</p><blockquote type=cite><div>one<br>two</div><div>three<br>four</div><blockquote type=cite>five<br>six</blockquote>"
          "<table><tr><td>a<td>b<tr><td>c<td>d</table><p>nine<br>ten</p></blockquote>")))
(arrive! "many-files" "Al <al@x.example>"
  (string-append "Content-Type: multipart/mixed; boundary=b\n\n" (repeat 250 "--b\nContent-Type: application/pdf\n\nx\n") "--b--\n"))
(mail/store:index!)

(test "HTML too large, in too many pieces or nested too deeply says so and offers to save it, above the plain text when there is one"
  (open! "large")
  (check (shows? "The HTML is 500 kB, too large to show. Save it\nthe plain one"))
  (open! "larger")
  (check (shows? "The HTML is 3.2 MB, too large to show. Save it\nthe plain one"))
  (check-equal? '() (buttons))
  (open! "pieces")
  (check (shows? "The HTML is 80 kB, in too many pieces to show. Save it\nthe plain one"))
  (open! "nested")
  (check (shows? "The HTML is 6 kB, nested too deeply to show. Save it"))
  (check (hides? "This message shows no text"))
  (open! "related")
  (check (shows? "The HTML is 500 kB, too large to show. Save it\nthe plain one"))
  (check-equal? 1 (length (buttons))))

(test "HTML with nothing to show gives way to the plain text, and is a button, as it may hide more than pictures"
  (open! "empty")
  (check (shows? "the plain one"))
  (check-equal? '("text/html  40 B") (buttons))
  (open! "hiding")
  (check (shows? "Hello."))
  (check (hides? "I agree"))
  (check-equal? '("text/html  64 B") (buttons)))

(test "plain text past 1,000,000 characters stops there, with how much more there is and an offer to save it"
  (open! "long")
  (check (shows? "The rest is 14 B. Save it"))
  (check (hides? "the end of it")))

(test "a message whose answers go elsewhere says where, and one whose answers go to its sender does not"
  (open! "reply-elsewhere")
  (check (shows? "Replies go to AL@x.example, eve@evil.example\n"))
  (open! "reply-same")
  (check (hides? "Replies go to")))

(define (starts-and-ends? s start end)
  (and (> (string-length s) (+ (string-length start) (string-length end)))
       (string=? start (substring s 0 (string-length start)))
       (string=? end (substring s (- (string-length s) (string-length end)) (string-length s)))))

(test "the address beside a name is the one mail comes from, whatever addresses the name holds"
  (open! "two-addresses")
  (check-equal? '("Bank <service@bank.example>  eve@evil.example") (mail-test/screens:headings))
  (open! "long-name")
  (check (starts-and-ends? (car (mail-test/screens:headings)) "service@paypal.example AAA" "…  eve@evil.example"))
  (check (shows? "Replies go to mallory@evil.example\n"))
  (open! "comment")
  (check-equal? '("service@paypal.example  eve@evil.example") (mail-test/screens:headings))
  (open! "bare")
  (check-equal? '("eve@evil.example") (mail-test/screens:headings)))

(define (hidden-quotations) (map test-user:element-text (filter (lambda (e) (mail-test/maildir:contains? (test-user:element-text e) "quoted lines")) (mail-test/screens:elements "ui-section-heading"))))

(test "quoted text over seven lines shows its first and last three and how many more there are, which TAB and a click open"
  (open! "quoted")
  (check-equal? 1 (length (hidden-quotations)))
  (let ([screen (lambda () (apply string-append (map test-user:element-text (mail-test/screens:elements "rich-text-quote"))))])
    (check (mail-test/maildir:contains? (screen) "line 3"))
    (check-equal? #f (mail-test/maildir:contains? (screen) "line 4"))
    (check-equal? #f (mail-test/maildir:contains? (screen) "line 18"))
    (check (mail-test/maildir:contains? (screen) "line 19"))
    (check (mail-test/maildir:contains? (screen) "short 4"))
    (mail-test/screens:goto! "15 more")
    (test-user:press! "TAB")
    (check (mail-test/maildir:contains? (screen) "line 18"))
    (test-user:press! "TAB")
    (check-equal? #f (mail-test/maildir:contains? (screen) "line 18"))
    (test-user:press! "C-s")
    (test-user:type! "line 12")
    (test-user:press! "RET")
    (check (mail-test/maildir:contains? (screen) "line 12"))))

(test "a quotation in a page is shown so too, cut inside a block and a quotation in it, and never inside a table"
  (open! "quoted-html")
  (check (shows? "one\ntwo\nthree\n5 more quoted lines\nfour\nfive\nsix\na\nb\nc\nd\nnine\nten\n")))

(test "200 attachments are buttons, and the rest are counted"
  (open! "many-files")
  (check-equal? 200 (length (buttons)))
  (check (shows? "and 50 more; w saves all")))

(define (browsed) (map cdr (filter (lambda (call) (equal? "tunaOpen" (car call))) (test-user:take-page-calls!))))

(test "RET on a link follows it, and l lists the message's links with their addresses, each once, to follow one"
  (open! "news-2@corpus.example")
  (mail-test/screens:goto! "Unsubscribe")
  (test-user:press! "RET")
  (check-equal? '("https://shop.example/unsubscribe?u=abc") (browsed))
  (let ([offered #f])
    (options:set! ask:choice-reader (lambda (question choices) (set! offered choices) (vector-ref (cadr choices) 1)))
    (mail-test/screens:press-until! "l" (lambda () offered))
    (options:unset! ask:choice-reader)
    (check-equal? '(("Shop the sale" . "https://shop.example/sale?utm_source=mail&utm_campaign=w26&id=9f8a7b6c5d4e3f2a1b0c")
                    ("Unsubscribe" . "https://shop.example/unsubscribe?u=abc"))
      (map (lambda (c) (cons (vector-ref c 0) (vector-ref c 2))) offered))
    (check-equal? '("https://shop.example/unsubscribe?u=abc") (browsed)))
  (open! "bare")
  (check (mail-test/maildir:contains? (mail-test/screens:refused-by "l") "No links in this message")))

(test "a link that names one site and goes to another asks first, in a page and in plain text"
  (open! "phish@corpus.example")
  (mail-test/screens:goto! "www.yourbank.example/login")
  (test-user:press! "RET")
  (check-equal? '("The link says www.yourbank.example but goes to login.yourbank.example.attacker.test. Open login.yourbank.example.attacker.test? (y or n) ")
    (minibuffer-test/screen:questions))
  (test-user:press! "n")
  (check-equal? '() (browsed))
  (check (shows? "Privacy Terms"))
  (check-equal? 3 (length (mail/view:links (mail-test/screens:view)))))

(test "without a message at point the keys that need one say so"
  (test-user:press! "M-<")
  (for-each (lambda (key) (check (mail-test/maildir:contains? (mail-test/screens:refused-by key) "No message here"))) '("h" "V" "l" "w")))
