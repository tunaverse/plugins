(import (tuna) (test) (test-runner) (tables) (options) (processes) (mail store) (mail-test maildir))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)

(define (subjects threads) (map mail/store:thread-subject threads))

(define (failure-message thunk)
  (guard (c [(mail/store:failed-condition? c) (condition-message c)]) (thunk) 'no-failure))

(define (thread-id-of query) (mail/store:thread-id (mail-test/maildir:thread-of query)))

(define (message-with id messages) (find (lambda (m) (string=? (mail/store:message-id m) id)) messages))

(define (shown id) (let ([m (car (mail/store:show (thread-id-of (string-append "id:" id))))]) m))

(define (file-of id) (car (mail-test/maildir:split-lines (mail-test/maildir:notmuch "search" "--output=files" "--exclude=false" (string-append "id:" id)))))

(test "a search returns threads newest first, each dated by its newest message; oldest-first dates each by its oldest"
  (let ([threads (mail/store:search "from:jay@example.org or from:alice@example.org")])
    (check-equal? '("Plans" "Lunch?") (subjects threads))
    (check-equal? 1796119200 (mail/store:thread-date (cadr threads))))
  (let ([threads (mail/store:search "from:jay@example.org or from:alice@example.org" (mail/store:search-settings oldest-first))])
    (check-equal? '("Lunch?" "Plans") (subjects threads))
    (check-equal? 1796115600 (mail/store:thread-date (car threads)))))

(test "a thread carries notmuch's authors string, its counts and the union of its tags"
  (let ([t (car (mail/store:search "from:alice"))])
    (check-equal? "Lunch?" (mail/store:thread-subject t))
    (check-equal? "Alice Example| Jay B" (mail/store:thread-authors t))
    (check-equal? 1 (mail/store:thread-matched t))
    (check-equal? 2 (mail/store:thread-total t))
    (check-equal? '("unread") (mail/store:thread-tags t))))

(test "a query Xapian refuses raises mail/store:&failed with Xapian's reason; a lenient one returns nothing"
  (check-equal? "A Xapian exception occurred parsing query: Didn't understand date specification 'foo'"
    (failure-message (lambda () (mail/store:search "date:foo..bar"))))
  (check-equal? "A Xapian exception occurred parsing query: Didn't understand date specification 'foo'"
    (failure-message (lambda () (mail/store:count '("tag:unread" "date:foo..bar")))))
  (check-equal? '() (mail/store:search "from:(")))

(test "counts come from one notmuch count, leaving the trash and spam folders and the excluded tags out unless asked"
  (let ([queries (list (mail/store:role-query (mail/store:role inbox)) "tag:unread" "tag:flagged")])
    (check-equal? '(7 4 1) (mail/store:count queries))
    (check-equal? '(7 6 1) (mail/store:count queries (mail/store:search-settings show-excluded)))
    (check-equal? '() (mail/store:count '()))))

(test "a thread shows its messages in thread order with depths, headers, tags, files and parts, every one matched"
  (let ([messages (mail/store:show (thread-id-of "id:m1@example.org"))])
    (check-equal? '("m1@example.org" "m2@example.org") (map mail/store:message-id messages))
    (check-equal? '(0 1) (map mail/store:message-depth messages))
    (check-equal? '(#t #t) (map mail/store:message-matched? messages))
    (check-equal? '(#f #f) (map mail/store:message-excluded? messages))
    (check-equal? "Alice Example <alice@example.org>" (mail/store:message-header (car messages) "from"))
    (check-equal? #f (mail/store:message-header (car messages) "Cc"))
    (check-equal? '("unread") (mail/store:message-tags (car messages)))
    (check-equal? (list (file-of "m1@example.org")) (mail/store:message-files (car messages)))
    (check-equal? 1796115600 (mail/store:message-date (car messages)))
    (check-equal? "Text of Lunch?.\n" (mail/store:part-text (car (mail/store:message-parts (car messages)))))))

(test "a query given to show marks the messages it matches; a message in the trash is listed, excluded"
  (let ([messages (mail/store:show (thread-id-of "id:m1@example.org") "from:alice")])
    (check-equal? '(#t #f) (map mail/store:message-matched? messages)))
  (let ([messages (mail/store:show (thread-id-of "id:g1@example.com") "from:gail")])
    (check-equal? '("g1@example.com" "g2@example.com" "g4@example.com") (map mail/store:message-id messages))
    (check-equal? '(#f #f #t) (map mail/store:message-excluded? messages))
    (check-equal? '(#t #t #t) (map mail/store:message-matched? messages))))

(test "when the query given to show matches nothing in the thread any more, the whole thread is listed unmatched"
  (let ([id (thread-id-of "id:g1@example.com")])
    (delete-file (find (lambda (f) (mail-test/maildir:contains? f "/INBOX/")) (mail-test/maildir:split-lines (mail-test/maildir:notmuch "search" "--output=files" "id:g1@example.com"))))
    (mail/store:index!)
    (let ([messages (mail/store:show id (mail/store:role-query (mail/store:role inbox)))])
      (check-equal? 3 (length messages))
      (check-equal? '(#f #f #f) (map mail/store:message-matched? messages)))))

(test "a text part holds its text decoded, an HTML part its HTML, an attachment no text but its name and encoded size"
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
    (check-equal? 32 (mail/store:part-encoded-size attachment))
    (check-equal? "attachment" (mail/store:part-disposition attachment))
    (check-equal? (string->utf8 "%PDF-1.4 fake attachment") (mail/store:part-bytes report attachment))))

(test "a message with unclosed MIME shows its parts; a file that is not mail is never a message"
  (let ([broken (shown "m6@example.net")])
    (check-equal? "Still readable.\n" (mail/store:part-text (car (mail/store:part-children (car (mail/store:message-parts broken)))))))
  (let ([before (mail/store:count '("*"))])
    (mail-test/maildir:write-file! (mail-test/maildir:home "Mail" "purelymail/INBOX/new/not-mail") "\x0;\x1;binary")
    (mail/store:index!)
    (check-equal? before (mail/store:count '("*")))))

(test "a message whose only file was renamed since the last index fails to show, naming the file, and shows after an index"
  (let* ([id (thread-id-of "id:m7@example.net")] [path (file-of "m7@example.net")])
    (rename-file path (string-append (path-parent path) "/renamed-" (path-last path)))
    (let ([message (failure-message (lambda () (mail/store:show id)))])
      (check-equal? (string-append "Error opening " path ": No such file or directory") message))
    (mail/store:index!)
    (check-equal? '("m7@example.net") (map mail/store:message-id (mail/store:show id)))))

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

(test "tags are every message's, sorted, excluded messages included"
  (check-equal? '("attachment" "draft" "flagged" "unread") (mail/store:tags "*"))
  (check-equal? '("unread") (mail/store:tags "path:\"purelymail/Trash/**\"")))

(test "a search for all mail, written * or blank, is every message outside the trash and spam folders"
  (let ([all (subjects (mail/store:search "*"))])
    (check-equal? all (subjects (mail/store:search "")))
    (check-equal? all (subjects (mail/store:search "  ")))
    (check-equal? #f (member "Old receipt" all))
    (check-equal? #f (member "You won" all))
    (check (member "Old receipt" (subjects (mail/store:search "*" (mail/store:search-settings show-excluded)))))))

(define (bare-count query) (string->number (car (mail-test/maildir:split-lines (mail-test/maildir:notmuch "count" "--" query)))))

(test "a query's parentheses cannot escape the folder terms: notmuch parses it alone"
  (check-equal? 0 (bare-count "tag:unread) or (tag:attachment"))
  (check-equal? '(0) (mail/store:count '("tag:unread) or (tag:attachment")))
  (check-equal? 6 (bare-count "tag:unread)"))
  (check-equal? '(4) (mail/store:count '("tag:unread)")))
  (check-equal? (mail/store:count '("*")) (mail/store:count '("  "))))
