#!tuna
(import (tuna) (test) (test-runner) (tables) (hooks) (options) (processes) (mail store) (mail-test maildir))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)

(define (subjects threads) (map mail/store:thread-subject threads))

(define (failure-message thunk)
  (guard (c [(mail/store:failed-condition? c) (condition-message c)]) (thunk) 'no-failure))

(define (thread-id-of query) (mail/store:thread-id (mail-test/maildir:thread-of query)))

(define (message-with id messages) (find (lambda (m) (string=? (mail/store:message-id m) id)) messages))

(define (shown id) (message-with id (mail-test/maildir:messages-with id)))

(define (ids-of messages) (map mail/store:message-id messages))

(define (file-of id) (car (mail-test/maildir:split-lines (mail-test/maildir:notmuch "search" "--output=files" "--exclude=false" (string-append "id:" id)))))

(test "a search returns threads newest first, each dated by its newest message, at most as many as asked for"
  (let ([threads (mail/store:search "from:jay@example.org or from:alice@example.org" 100 #f)])
    (check-equal? '("Plans" "Lunch?") (subjects threads))
    (check-equal? 1796119200 (mail/store:thread-date (cadr threads))))
  (check-equal? '("Plans") (subjects (mail/store:search "from:jay@example.org or from:alice@example.org" 1 #f))))

(test "a thread carries notmuch's authors string, its counts and the union of its tags"
  (let ([t (car (mail/store:search "from:alice" 100 #f))])
    (check-equal? "Lunch?" (mail/store:thread-subject t))
    (check-equal? "Alice Example| Jay B" (mail/store:thread-authors t))
    (check-equal? 1 (mail/store:thread-matched t))
    (check-equal? 2 (mail/store:thread-total t))
    (check-equal? '("unread") (mail/store:thread-tags t))
    (check-equal? '("m1@example.org") (mail/store:thread-matched-ids t))
    (check-equal? '("m1@example.org" "m2@example.org") (list-sort string<? (mail/store:thread-ids t)))))

(test "a query Xapian refuses raises mail/store:&failed with Xapian's reason; a lenient one returns nothing"
  (check-equal? "A Xapian exception occurred parsing query: Didn't understand date specification 'foo'"
    (failure-message (lambda () (mail/store:search "date:foo..bar" 100 #f))))
  (check-equal? "A Xapian exception occurred parsing query: Didn't understand date specification 'foo'"
    (failure-message (lambda () (mail/store:count "date:foo..bar"))))
  (check-equal? '() (mail/store:search "from:(" 100 #f)))

(test "a count is of messages, leaving the trash and spam folders out"
  (check-equal? '(7 4 1)
    (map mail/store:count (list (mail/store:role-query (mail/store:role inbox)) "tag:unread" "tag:flagged"))))

(test "a thread gives the id of every message, newest first, and each is read with its headers, tags, files and parts"
  (let ([messages (mail-test/maildir:messages-with "m1@example.org")])
    (check-equal? '("m2@example.org" "m1@example.org") (mail/store:thread-message-ids (thread-id-of "id:m1@example.org") #f))
    (check-equal? '("m1@example.org" "m2@example.org") (ids-of messages))
    (check-equal? "Alice Example <alice@example.org>" (mail/store:message-header (car messages) "from"))
    (check-equal? #f (mail/store:message-header (car messages) "Cc"))
    (check-equal? '("unread") (mail/store:message-tags (car messages)))
    (check-equal? (list (file-of "m1@example.org")) (mail/store:message-files (car messages)))
    (check-equal? 1796115600 (mail/store:message-date (car messages)))
    (check-equal? #f (mail/store:message-too-large? (car messages)))
    (check-equal? "Text of Lunch?.\n" (mail/store:part-text (car (mail/store:message-parts (car messages)))))))

(test "messages are read in the order asked for, until the procedure given them has enough"
  (let ([read '()] [ids '("m3@example.se" "m1@example.org" "none@example.org" "m5@example.net" "m2@example.org")])
    (define (read-until id)
      (set! read '())
      (mail/store:read-messages ids
        (lambda (m) (set! read (cons (mail/store:message-id m) read)) (not (equal? id (mail/store:message-id m)))))
      (reverse read))
    (check-equal? '("m3@example.se" "m1@example.org" "m5@example.net" "m2@example.org") (read-until #f))
    (check-equal? '("m3@example.se" "m1@example.org") (read-until "m1@example.org"))))

(test "messages are given without their parts where only headers and tags are asked for, and those that are gone are left out"
  (let ([messages (mail/store:messages '("m5@example.net" "none@example.org" "m1@example.org"))])
    (check-equal? '("m5@example.net" "m1@example.org") (ids-of messages))
    (check-equal? '(() ()) (map mail/store:message-parts messages))
    (check-equal? '("Dan <dan@example.net>" "Alice Example <alice@example.org>") (map (lambda (m) (mail/store:message-header m "From")) messages))
    (check-equal? '("unread") (mail/store:message-tags (cadr messages)))
    (check-equal? '() (mail/store:messages '()))))

(test "a message kept without its text keeps the rest of its parts"
  (let* ([message (mail/store:without-text (shown "m5@example.net"))] [parts (mail/store:part-children (car (mail/store:message-parts message)))])
    (check-equal? '(#f #f) (map mail/store:part-text parts))
    (check-equal? '("text/plain" "application/pdf") (map mail/store:part-type parts))
    (check-equal? (string->utf8 "%PDF-1.4 fake attachment") (mail/store:part-bytes message (cadr parts)))))

(test "a message in the trash is not of its thread, unless hidden mail is asked for"
  (let ([id (thread-id-of "id:g1@example.com")])
    (check-equal? '("g2@example.com" "g1@example.com") (mail/store:thread-message-ids id #f))
    (check-equal? '("g4@example.com" "g2@example.com" "g1@example.com") (mail/store:thread-message-ids id #t))))

(test "a reply forged into a thread and caught as spam is left out of it"
  (mail-test/maildir:add-message! "purelymail/Junk"
    (mail-test/maildir:simple-message "forged@evil.example" "Dan <dan@example.net>" "jay@example.org" "Re: Report"
      "Fri, 04 Dec 2026 10:00:00 +0000" (cons "In-Reply-To" "<m5@example.net>") (cons "References" "<m5@example.net>")))
  (mail/store:index!)
  (check-equal? '("m5@example.net") (ids-of (mail-test/maildir:messages-with "m5@example.net")))
  (check-equal? '("m5@example.net" "forged@evil.example") (ids-of (mail-test/maildir:messages-with "m5@example.net" #t))))

(test "a thread that is gone has no messages"
  (check-equal? '() (mail/store:thread-message-ids "00000000000fffff" #f)))

(test "a text part holds its text decoded, an HTML part its HTML, an attachment no text but its name and about its size"
  (let ([html (car (mail/store:message-parts (shown "m4@shop.example")))])
    (check-equal? "text/html" (mail/store:part-type html))
    (check-equal? "<p>Café sale</p>\n" (mail/store:part-text html)))
  (let* ([report (shown "m5@example.net")]
         [mixed (car (mail/store:message-parts report))]
         [attachment (cadr (mail/store:part-children mixed))])
    (check-equal? "multipart/mixed" (mail/store:part-type mixed))
    (check-equal? "See the report." (mail/store:part-text (car (mail/store:part-children mixed))))
    (check-equal? "r\xe9;port\x202e;.pdf" (mail/store:part-file-name attachment))
    (check-equal? #f (mail/store:part-text attachment))
    (check-equal? 23 (mail/store:part-size attachment))
    (check-equal? "attachment" (mail/store:part-disposition attachment))
    (check-equal? (string->utf8 "%PDF-1.4 fake attachment") (mail/store:part-bytes report attachment))))

(test "a message with unclosed MIME shows its parts; a file that is not mail is never a message"
  (let ([broken (shown "m6@example.net")])
    (check-equal? "Still readable.\n" (mail/store:part-text (car (mail/store:part-children (car (mail/store:message-parts broken)))))))
  (let ([before (mail/store:count "*")])
    (mail-test/maildir:write-file! (mail-test/maildir:home "Mail" "purelymail/INBOX/new/not-mail") "\x0;\x1;binary")
    (mail/store:index!)
    (check-equal? before (mail/store:count "*"))))

;; mbsync renames a file whose flags changed on the server.
(define (rename! id)
  (let ([path (file-of id)])
    (rename-file path (string-append (path-parent path) "/renamed-" (path-last path)))))

(test "a file renamed since the last index is found by an index, whichever way its message is read"
  (let* ([id (thread-id-of "id:m7@example.net")] [message (shown "m7@example.net")] [part (car (mail/store:message-parts message))])
    (rename! "m7@example.net")
    (check-equal? '("m7@example.net") (ids-of (mail-test/maildir:thread-messages id #f)))
    (rename! "m7@example.net")
    (check-equal? '("m7@example.net") (ids-of (mail/store:messages '("m7@example.net"))))
    (rename! "m7@example.net")
    (check-equal? "Text of Re: Re: Re: plans.\n" (utf8->string (mail/store:part-bytes message part)))
    (rename! "m7@example.net")
    (check (mail-test/maildir:contains? (utf8->string (mail/store:raw message)) "Message-ID: <m7@example.net>"))
    (rename! "m7@example.net")
    (check-equal? "Re: Re: Re: plans" (cdr (assoc "Subject" (mail/store:reply-headers message))))
    (rename! "m7@example.net")
    (check-equal? "Rae <rae@example.net>" (cdr (assoc "To" (mail/store:reply-to-sender-headers message))))))

(test "a read that indexed first tells mail/store:changed once, and one that did not, or still fails, tells nothing"
  (let ([changes 0] [message (shown "m7@example.net")] [id (thread-id-of "id:m7@example.net")])
    (define (changes-during thunk) (set! changes 0) (thunk) changes)
    (define (note!) (set! changes (fx+ changes 1)))
    (hooks:add! mail/store:changed note!)
    (check-equal? 0 (changes-during (lambda () (mail/store:raw message))))
    (rename! "m7@example.net")
    (check-equal? 1 (changes-during (lambda () (mail/store:raw message))))
    (rename! "m7@example.net")
    (check-equal? 1 (changes-during (lambda () (mail-test/maildir:thread-messages id #f))))
    (let ([path (file-of "m7@example.net")])
      (mail-test/maildir:run! "chmod" "000" path)
      (check-equal? 0
        (changes-during
          (lambda ()
            (check (mail-test/maildir:contains? (failure-message (lambda () (mail-test/maildir:thread-messages id #f))) "Error opening ")))))
      (mail-test/maildir:run! "chmod" "644" path))
    (hooks:remove! mail/store:changed note!)))

(test "a folder that vanishes while its thread is open takes its messages out of the thread, and reading one says why it cannot"
  (mail-test/maildir:add-message! "purelymail/Projects"
    (mail-test/maildir:simple-message "p1@example.net" "Pat <pat@example.net>" "jay@example.org" "Project" "Fri, 04 Dec 2026 10:00:00 +0000"))
  (mail/store:index!)
  (let ([id (thread-id-of "id:p1@example.net")] [message (shown "p1@example.net")])
    (mail-test/maildir:run! "rm" "-r" (string-append (mail-test/maildir:mail-root) "/purelymail/Projects"))
    (check-equal? '() (mail-test/maildir:thread-messages id #f))
    (check (string? (failure-message (lambda () (mail/store:raw message)))))))

(test "a message's raw bytes are its file's"
  (check-equal? (mail-test/maildir:read-file (file-of "m1@example.org")) (mail/store:raw (shown "m1@example.org"))))

(test "reply headers answer everyone but the user, from the address the message was sent to"
  (check-equal?
    '(("Subject" . "Re: Invoice 331") ("From" . "Jay B <jay@example.org>")
      ("To" . "Björn <bjorn@example.se>, Carol <carol@example.org>")
      ("In-Reply-To" . "<m3@example.se>") ("References" . "<m3@example.se>"))
    (mail/store:reply-headers (shown "m3@example.se")))
  (let ([plans (shown "m7@example.net")])
    (check-equal?
      '(("Subject" . "Re: Re: Re: plans") ("From" . "Jay B <hello@example.org>") ("To" . "Rae <rae@example.net>")
        ("Cc" . "Gina <gina@example.net>") ("In-Reply-To" . "<m7@example.net>") ("References" . "<m7@example.net>"))
      (mail/store:reply-headers plans))
    (check-equal?
      '(("Subject" . "Re: Re: Re: plans") ("From" . "Jay B <hello@example.org>") ("To" . "Rae <rae@example.net>")
        ("In-Reply-To" . "<m7@example.net>") ("References" . "<m7@example.net>"))
      (mail/store:reply-to-sender-headers plans))))

(test "a reply's From takes its account's from-name"
  (tables:set! mail/store:accounts "purelymail"
    (mail/store:account [maildir "purelymail"] [addresses "jay@example.org" "hello@example.org"] [from-name "Jay at home"]))
  (check-equal? "Jay at home <hello@example.org>" (cdr (assoc "From" (mail/store:reply-headers (shown "m7@example.net")))))
  (mail-test/maildir:use-accounts!))

(test "a header is read from a message's bytes, folded lines joined, whatever its case, and never from the body"
  (let ([value (lambda (text name) (mail/store:header-value (string->utf8 text) name))])
    (check-equal? "<a@b>" (value "Subject: x\r\nMESSAGE-ID:\r\n <a@b>\r\n\r\nhi\r\n" "Message-ID"))
    (check-equal? "one two\tthree" (value "To: x\nSubject: one\n two\n\tthree\nDate: y\n\nhi\n" "subject"))
    (check-equal? "" (value "Subject:\n\nhi\n" "Subject"))
    (check-equal? "first" (value "Subject: first\nSubject: second\n\n" "Subject"))
    (check-equal? #f (value "To: x\n\nSubject: in the body\n" "Subject"))
    (check-equal? #f (value "\nSubject: in the body\n\n" "Subject"))
    (check-equal? #f (value "Subject-Line: x\n\n" "Subject"))
    (check-equal? #f (value "" "Subject"))))

(test "tags are every message's, sorted, excluded messages included"
  (check-equal? '("attachment" "draft" "flagged" "unread") (mail/store:tags)))

(test "a search for all mail, written * or blank, is every message outside the trash and spam folders"
  (let ([all (subjects (mail/store:search "*" 100 #f))])
    (check-equal? all (subjects (mail/store:search "" 100 #f)))
    (check-equal? all (subjects (mail/store:search "  " 100 #f)))
    (check-equal? #f (member "Old receipt" all))
    (check-equal? #f (member "You won" all))
    (check (member "Old receipt" (subjects (mail/store:search "*" 100 #t))))))

(define (bare-count query) (string->number (car (mail-test/maildir:split-lines (mail-test/maildir:notmuch "count" "--" query)))))

(test "a query's parentheses cannot escape the folder terms: notmuch parses it alone"
  (check-equal? 0 (bare-count "tag:unread) or (tag:attachment"))
  (check-equal? 0 (mail/store:count "tag:unread) or (tag:attachment"))
  (check-equal? (bare-count "tag:unread") (bare-count "tag:unread)"))
  (check-equal? (mail/store:count "tag:unread") (mail/store:count "tag:unread)"))
  (check-equal? (mail/store:count "*") (mail/store:count "  ")))

(test "Chinese inside a sentence is found by a word of it"
  (mail-test/maildir:add-message! "purelymail/INBOX"
    (mail-test/maildir:message-text
      '(("From" . "Mei <mei@example.net>") ("To" . "jay@example.org") ("Subject" . "Meeting") ("Message-ID" . "<cjk@example.net>")
        ("Date" . "Sat, 05 Dec 2026 10:00:00 +0000") ("MIME-Version" . "1.0") ("Content-Type" . "text/plain; charset=utf-8"))
      "请看新的会议日程安排，谢谢\n"))
  (mail/store:index!)
  (check-equal? '("Meeting") (subjects (mail/store:search "日程" 100 #f))))

(test "a limit that is not a positive number is refused"
  (check-equal? "not a positive number"
    (guard (c [(message-condition? c) (condition-message c)]) (mail/store:search "*" 0 #f) 'no-raise)))
