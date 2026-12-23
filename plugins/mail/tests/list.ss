(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (buffers) (document) (views) (layout) (options) (tables) (keys) (commands)
        (echo-area) (mail) (mail store) (mail sync) (mail list) (mail-test maildir) (mail-test screens))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(mail-test/maildir:stub-msmtp! "--file=/none")
(options:set! mail/sync:command #f)

(define (press-until-shown! keys name) (mail-test/screens:press-until-shown! keys name))

(define (starts? s start)
  (and (fx>= (string-length s) (string-length start)) (string=? start (substring s 0 (string-length start)))))

(define inbox-lines
  '("Frank Re: Re: plans" "Eve Broken" "Dan Report" "Shop Sale" "Björn Invoice 331" "Gail Gmail hello" "Alice Example, Jay B Lunch?"))

(test "M-x mail opens the inbox of every account, a row a thread, newest first, with point on the first"
  (test-user:press! "M-x")
  (test-user:type! "mail")
  (press-until-shown! "RET" "*mail: inbox*")
  (check-equal? inbox-lines (mail-test/screens:lines))
  (check-equal? "Frank Re: Re: plans" (mail-test/screens:line-at-point)))

(test "a row shows a star, senders, subject, tags, file, the number of messages and the date, and is marked while unread"
  (mail/store:tag! '("m3@example.se") '("+work" "+to do"))
  (mail-test/screens:wait-until (lambda () (pair? (mail-test/screens:row-text "Invoice" "mail-row-tag"))))
  (check-equal? '("★") (mail-test/screens:row-text "Invoice" "mail-row-star"))
  (check-equal? '("Björn ") (mail-test/screens:row-text "Invoice" "mail-row-senders"))
  (check-equal? '("Invoice 331") (mail-test/screens:row-text "Invoice" "mail-row-subject"))
  (check-equal? '("to do" "work") (mail-test/screens:row-text "Invoice" "mail-row-tag"))
  (check-equal? '("file") (mail-test/screens:row-text "Report" "mail-row-tag"))
  (check-equal? '("2") (mail-test/screens:row-text "Lunch?" "mail-row-count"))
  (check-equal? '() (mail-test/screens:row-text "Invoice" "mail-row-count"))
  (check-equal? '("") (mail-test/screens:row-text "Report" "mail-row-star"))
  (check-equal? '("true" #f)
    (map (lambda (part) (test-user:element-attribute (mail-test/screens:row part) "data-unread")) '("Report" "Invoice"))))

(test "a date is an hour today, a day this year, and else a whole date; a message without one says so"
  (let ([text (lambda (seconds now) (eval-in-module `(%date-text ,seconds ,now) '(mail list)))]
        [at (lambda (hour day month year) (time-second (date->time-utc (make-date 0 5 4 hour day month year))))])
    (check-equal? '("09:04" "18 Dec" "1 Jan" "2025-12-31" "2027-01-01" "no date")
      (map (lambda (seconds) (text seconds (at 15 21 12 2026)))
           (list (at 9 21 12 2026) (at 9 18 12 2026) (at 9 1 1 2026) (at 9 31 12 2025) (at 9 1 1 2027) 0)))))

(test "a subject or a sender that would reorder or break its row is cleaned, and one that is empty says so"
  (mail-test/maildir:add-message! "purelymail/INBOX"
    (mail-test/maildir:message-text
      '(("From" . "=?utf-8?q?Mal=E2=80=AElory?= <mal@example.net>") ("To" . "jay@example.org") ("Subject" . "=?utf-8?q?invoice=E2=80=AEfdp=2Eexe=0Anext?=")
        ("Message-ID" . "<odd1@example.net>") ("Date" . "Sat, 21 Nov 2026 09:00:00 +0000"))
      "x\n"))
  (mail-test/maildir:add-message! "purelymail/INBOX"
    (mail-test/maildir:message-text '(("To" . "jay@example.org") ("Message-ID" . "<odd2@example.net>") ("Date" . "Fri, 20 Nov 2026 09:00:00 +0000")) "x\n"))
  (mail-test/screens:press-until! "g" (lambda () (fx= 9 (length (mail-test/screens:lines)))))
  (check-equal? '("Mallory invoicefdp.exe next" "no sender no subject") (list-tail (mail-test/screens:lines) 7)))

(test "n and p go by threads"
  (test-user:press! "n n")
  (check-equal? "Dan Report" (mail-test/screens:line-at-point))
  (test-user:press! "p")
  (check-equal? "Eve Broken" (mail-test/screens:line-at-point)))

(test "the threads meant are those the region touches, else the one at point"
  (let ([subjects (lambda () (map mail/store:thread-subject (mail/list:threads (mail-test/screens:view))))])
    (mail-test/screens:goto! "Broken")
    (check-equal? '("Broken") (subjects))
    (test-user:press! "C-a C-SPC n n")
    (check-equal? '("Broken" "Report") (subjects))
    (test-user:press! "C-f")
    (check-equal? '("Broken" "Report" "Sale") (subjects))
    (test-user:press! "C-g")
    (check-equal? '("Sale") (subjects))))

(test "a list takes no typed text, and its rows copy as text"
  (let ([before (mail-test/screens:lines)])
    (mail-test/screens:goto! "Eve")
    (mail-test/screens:refused-by "x")
    (check-equal? before (mail-test/screens:lines))))

(test "j and a letter go to each list, the trash and spam among them, and q goes back and closes it"
  (for-each
    (lambda (key name lines)
      (press-until-shown! (string-append "j " key) (format "*mail: ~a*" name))
      (check-equal? lines (mail-test/screens:lines))
      (press-until-shown! "q" "*mail: inbox*")
      (check-equal? #f (buffers:find (format "*mail: ~a*" name))))
    '("f" "s" "d" "t" "!")
    '("starred" "sent" "drafts" "trash" "spam")
    '(("Björn Invoice 331")
      ("Jay B Plans" "Jay B, Alice Example Lunch?")
      ("Jay B Draft to Gail")
      ("Gail Gmail hello" "Old Shop Old receipt")
      ("Jay B You won")))
  (press-until-shown! "j u" "*mail: unread*")
  (check-equal? '("Dan Report" "Shop Sale" "Gail Gmail hello") (list-head (mail-test/screens:lines) 3))
  (press-until-shown! "j a" "*mail: all mail*")
  (check (member "Jay B Plans" (mail-test/screens:lines)))
  (check-equal? #f (member "Jay B You won" (mail-test/screens:lines)))
  (press-until-shown! "j i" "*mail: inbox*"))

(test "a saved search of the user's own has its key too"
  (tables:set! mail/list:saved-searches "p" (mail/list:saved-search "purelymail inbox" "folder:purelymail/INBOX" #f))
  (press-until-shown! "j p" "*mail: purelymail inbox*")
  (check-equal? #f (member "Gail Gmail hello" (mail-test/screens:lines)))
  (press-until-shown! "q" "*mail: inbox*"))

(define (search! key query lines)
  (test-user:press! key)
  (test-user:type! query)
  (mail-test/screens:press-until! "RET" (lambda () (equal? lines (mail-test/screens:lines)))))

(test "s lists what a notmuch query finds, the trash and spam left out, and C-u s with them"
  (search! "s" "from:gail" '("Gail Gmail hello"))
  (check-equal? "*mail: from:gail*" (mail-test/screens:shown-name))
  (search! "s" "receipt" '("No mail here"))
  (search! "C-u s" "receipt" '("Old Shop Old receipt"))
  (press-until-shown! "q" "*mail: receipt*")
  (press-until-shown! "q" "*mail: from:gail*"))

(test "a word of Chinese or Japanese is found inside a sentence, and an empty search finds all mail"
  (mail-test/maildir:add-message! "purelymail/Archive"
    (mail-test/maildir:message-text
      '(("From" . "=?utf-8?b?5bGx55Sw5aSq6YOO?= <y@example.jp>") ("To" . "jay@example.org") ("Subject" . "=?utf-8?b?5omT44Gh5ZCI44KP44Gb44Gu5pel56iL44Gr44Gk44GE44Gm?=")
        ("Message-ID" . "<cjk@example.jp>") ("Date" . "Thu, 19 Nov 2026 09:00:00 +0000"))
      "x\n"))
  (mail/store:index!)
  (search! "s" "日程" '("山田太郎 打ち合わせの日程について"))
  (check-equal? "*mail: 日程*" (mail-test/screens:shown-name))
  (test-user:press! "q s")
  (mail-test/screens:press-until! "RET" (lambda () (member "Jay B Plans" (mail-test/screens:lines))))
  (press-until-shown! "q" "*mail: from:gail*"))

(test "/ changes the search shown, starting from its query, and keeps the trash and spam it shows"
  (test-user:press! "/")
  (test-user:type! " or from:dan")
  (press-until-shown! "RET" "*mail: from:gail or from:dan*")
  (check-equal? '("Dan Report" "Gail Gmail hello") (mail-test/screens:lines))
  (press-until-shown! "j t" "*mail: trash*")
  (test-user:press! "/")
  (test-user:type! " or from:dan")
  (mail-test/screens:press-until! "RET" (lambda () (member "Dan Report" (mail-test/screens:lines))))
  (check (member "Old Shop Old receipt" (mail-test/screens:lines)))
  (press-until-shown! "j i" "*mail: inbox*"))

(test "a query notmuch refuses says Xapian's reason, and leaves what was shown"
  (let ([before (buffers:all)])
    (test-user:press! "s")
    (test-user:type! "date:foo..bar")
    (check (mail-test/maildir:contains? (mail-test/screens:refused-by "RET") "Didn't understand date specification 'foo'"))
    (check-equal? "*mail: inbox*" (mail-test/screens:shown-name))
    (check-equal? '() (filter (lambda (b) (and (not (memq b before)) (starts? (buffers:name b) "*mail"))) (buffers:all)))))

(test "C-g at a question goes nowhere"
  (test-user:press! "j C-g")
  (test-user:press! "s C-g")
  (check-equal? "*mail: inbox*" (mail-test/screens:shown-name)))

(test "M-x offers a list's commands only in a list, and the commands that open one anywhere"
  (check-equal? (list (list mail/list:mode) (list mail/list:mode) (list mail/list:mode) (list mail/list:mode) #f #f #f #f)
    (map (lambda (c) (tables:ref commands:command-modes c #f))
         (list mail:open mail:open-in-other-view mail:display mail:change-search mail:mail mail:search mail:go-to-list mail:sync))))

(test "M-x mail indexes too, so mail moved while no Tuna indexed it is in its place"
  (let ([path (car (mail-test/maildir:split-lines (mail-test/maildir:notmuch "search" "--output=files" "id:m4@shop.example")))])
    (check (member "Shop Sale" (mail-test/screens:lines)))
    (rename-file path (string-append (mail-test/maildir:mail-root) "/purelymail/Archive/cur/" (path-last path) ":2,"))
    (mail:mail)
    (mail-test/screens:wait-until (lambda () (not (member "Shop Sale" (mail-test/screens:lines)))))))

(test "q closes the list and shows what was there before mail"
  (for-each (lambda (b) (when (starts? (buffers:name b) "*mail: ") (unless (eq? b (mail-test/screens:shown)) (buffers:kill! b)))) (buffers:all))
  (let ([notes (buffers:make "notes" "x\n")])
    (layout:switch-to-buffer notes)
    (mail:mail)
    (press-until-shown! "q" "notes")
    (check-equal? #f (buffers:find "*mail: inbox*"))))
