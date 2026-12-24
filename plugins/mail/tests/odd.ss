#!tuna
(import (tuna) (test) (test-runner) (options) (processes) (mail store) (mail-test maildir) (mail-test memory))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)

(define (bytes . parts)
  (let-values ([(out done) (open-bytevector-output-port)])
    (for-each (lambda (p) (put-bytevector out (if (string? p) (string->utf8 p) p))) parts)
    (done)))

(define (arrive! message) (mail-test/maildir:add-message! "purelymail/INBOX" message "S"))

(define (in-thread id parent minute)
  (string-append "From: Al <al@example.net>\nTo: jay@example.org\nSubject: Re: odd\nMessage-ID: <" id ">\n"
    (format "Date: Tue, 08 Dec 2026 ~2,'0d:~2,'0d:00 +0000\n" (fxquotient minute 60) (fxremainder minute 60))
    (if parent (string-append "In-Reply-To: <" parent ">\nReferences: <" parent ">\n") "")
    "MIME-Version: 1.0\n"))

(define (failure-message thunk)
  (guard (c [(mail/store:failed-condition? c) (condition-message c)]) (thunk) 'no-failure))

(define (ids-of messages) (map mail/store:message-id messages))

(define (all-parts message)
  (let walk ([parts (mail/store:message-parts message)])
    (apply append (map (lambda (p) (cons p (walk (mail/store:part-children p)))) parts))))

(define (first-text message) (exists mail/store:part-text (all-parts message)))

(arrive! (string-append (in-thread "good@x" #f 0) "Content-Type: text/plain\n\nfine\n"))
(arrive! (bytes (in-thread "unknown@x" "good@x" 1) "Content-Type: text/plain; charset=x-gbk\nContent-Transfer-Encoding: 8bit\n\ncaf" #vu8(#xe9 #xff) " au lait\n"))
(arrive! (bytes (in-thread "surrogate@x" "good@x" 2) "Content-Type: text/plain; charset=utf-8\nContent-Transfer-Encoding: 8bit\n\nx" #vu8(#xf4 #x90 #x80 #x80) "z\n"))
(arrive! (bytes "From: Old <old@example.net>\nTo: jay@example.org\nSubject: Re: odd\nMessage-ID: <nomime@x>\nReferences: <good@x>\nDate: Tue, 08 Dec 2026 00:03:00 +0000\n\ncaf" #vu8(#xe9) "\n"))
(arrive! (string-append (in-thread "deep@x" "good@x" 4)
           (apply string-append (map (lambda (i) (format "Content-Type: multipart/mixed; boundary=\"b~a\"\n\n--b~a\n" i i)) (iota 600)))
           "Content-Type: text/plain\n\nbottom"
           (apply string-append (map (lambda (i) (format "\n--b~a--\n" i)) (reverse (iota 600))))))
(mail/store:index!)

(test "a thread with bytes in no known encoding and with parts 600 deep opens whole, a bad byte shown as U+FFFD"
  (let ([messages (mail-test/maildir:messages-with "good@x")])
    (check-equal? '("good@x" "unknown@x" "surrogate@x" "nomime@x" "deep@x") (ids-of messages))
    (check-equal? "fine\n" (first-text (car messages)))
    (check (mail-test/maildir:contains? (first-text (cadr messages)) "\xfffd;"))
    (check (mail-test/maildir:contains? (first-text (cadr messages)) " au lait"))
    (check (mail-test/maildir:contains? (first-text (caddr messages)) "z"))
    (check (fx> (length (all-parts (list-ref messages 4))) 600))))

(test "a message inside a message keeps its headers and its parts"
  (arrive! (string-append (in-thread "forward@x" #f 10)
             "Content-Type: multipart/mixed; boundary=b\n\n--b\nContent-Type: text/plain\n\nsee\n--b\nContent-Type: message/rfc822\n\n"
             "From: Inner <inner@example.net>\nTo: al@example.net\nSubject: The first letter\nDate: Mon, 07 Dec 2026 09:00:00 +0000\n\ninner text\n--b--\n"))
  (mail/store:index!)
  (let* ([mixed (car (mail/store:message-parts (car (mail-test/maildir:messages-with "forward@x"))))]
         [inner (cadr (mail/store:part-children mixed))])
    (check-equal? '() (mail/store:part-headers mixed))
    (check-equal? "message/rfc822" (mail/store:part-type inner))
    (check-equal? '("Inner <inner@example.net>" "The first letter")
      (map (lambda (name) (cdr (assoc name (mail/store:part-headers inner)))) '("From" "Subject")))
    (check-equal? '("inner text") (map mail/store:part-text (mail/store:part-children inner)))))

(test "600 replies in a row open, and can be archived"
  (do ([i 0 (fx+ i 1)]) ((fx= i 600))
    (arrive! (string-append (in-thread (format "chain~a@x" i) (and (fx> i 0) (format "chain~a@x" (fx- i 1))) i)
               "Content-Type: text/plain\n\nhi\n")))
  (mail/store:index!)
  (let ([thread (mail-test/maildir:thread-of "id:chain0@x")])
    (check-equal? (map (lambda (i) (format "chain~a@x" i)) (iota 600))
      (ids-of (mail-test/maildir:thread-messages (mail/store:thread-id thread) #f)))
    (mail-test/maildir:hear!)
    (check-equal? 600 (mail/store:archive (mail/store:thread-ids thread) "1 thread"))
    (check-equal? '("Archiving 600 messages…" "Archived 1 thread") (mail-test/maildir:said))
    (check-equal? '("purelymail/Archive") (mail-test/maildir:message-folders "chain599@x"))))

;; JSON writes each control character as six bytes.
(define heavy (make-bytevector 12000000 1))

(test "a search keeps 1,000 characters of a subject and of its senders, and a subject whose row passes the limit leaves the other rows"
  (define (named id subject day)
    (bytes "From: " (make-string 5000 #\f) " <al@example.net>\nTo: jay@example.org\nSubject: " subject "\nMessage-ID: <" id ">\n"
      (format "Date: ~a Dec 2025 09:00:00 +0000\n\nbig subjects\n" day)))
  (arrive! (named "s1@x" "first" "01"))
  (arrive! (named "s2@x" (make-string 3000000 #\s) "02"))
  (arrive! (named "s3@x" heavy "03"))
  (arrive! (named "s4@x" "last" "04"))
  (mail/store:index!)
  (let ([rows (mail/store:search "big subjects" 100 #f)])
    (check-equal? '("s4@x" "s3@x" "s2@x" "s1@x") (apply append (map mail/store:thread-matched-ids rows)))
    (check-equal? '(1 1 1 1) (map mail/store:thread-total rows))
    (check-equal? '(4 0 1000 5) (map (lambda (t) (string-length (mail/store:thread-subject t))) rows))
    (check-equal? '(1000 0 1000 1000) (map (lambda (t) (string-length (mail/store:thread-authors t))) rows))
    (check-equal? '(#t #t #t #t) (map (lambda (t) (equal? (mail/store:thread-tags t) '())) rows))
    (check-equal? '("s4@x" "s3@x") (apply append (map mail/store:thread-ids (mail/store:search "big subjects" 2 #t)))))
  ;; Mail that arrives after the newer half is read pushes its last thread
  ;; into the older half.
  (let ([arrived? #f])
    (define (arrive-between next offset . arguments)
      (when (and (fx> offset 0) (not arrived?))
        (set! arrived? #t)
        (arrive! (named "s5@x" "newest" "05"))
        (mail-test/maildir:notmuch "new"))
      (apply next offset arguments))
    (advice-add! mail/store:%threads-within arrive-between)
    (let ([ids (apply append (map mail/store:thread-ids (mail/store:search "big subjects" 4 #f)))])
      (advice-remove! mail/store:%threads-within arrive-between)
      (check arrived?)
      (check-equal? '("s4@x" "s3@x" "s2@x") ids)))
  (mail/store:delete '("s1@x" "s2@x" "s3@x" "s4@x" "s5@x") "5 threads")
  (check-equal? '() (mail/store:search "big subjects" 100 #f)))

(test "messages of 12 MB of control characters, in the middle and newest, give their headers and leave the rest of the thread open"
  (arrive! (string-append (in-thread "h1@x" #f 0) "Content-Type: text/plain\n\nfirst\n"))
  (arrive! (bytes (in-thread "h2@x" "h1@x" 1) "Content-Type: text/plain\n\n" heavy))
  (arrive! (string-append (in-thread "h3@x" "h1@x" 2) "Content-Type: text/plain\n\nthird\n"))
  (arrive! (bytes (in-thread "h4@x" "h1@x" 3) "Content-Type: text/plain\n\n" heavy))
  (mail/store:index!)
  (let ([messages (mail-test/maildir:messages-with "h1@x")])
    (check-equal? '("h1@x" "h2@x" "h3@x" "h4@x") (ids-of messages))
    (check-equal? '(#f #t #f #t) (map mail/store:message-too-large? messages))
    (check-equal? '("first\n" #f "third\n" #f) (map first-text messages))
    (check-equal? "Al <al@example.net>" (mail/store:message-header (cadr messages) "From"))
    (check (fx> (bytevector-length (mail/store:raw (cadr messages))) 12000000))))

(test "an answer of notmuch's that is no JSON is a failure of notmuch's"
  (let ([path (mail-test/maildir:home "bin" "notmuch-broken")])
    (mail-test/maildir:write-file! path "#!/bin/sh\nif [ \"$1\" = search ]; then echo '[{'; else exec notmuch \"$@\"; fi\n")
    (mail-test/maildir:run! "chmod" "+x" path)
    (options:set! mail/store:notmuch-program path)
    (check-equal? "notmuch's answer cannot be read" (failure-message (lambda () (mail/store:search "*" 10 #f))))
    (check-equal? "notmuch's answer cannot be read" (failure-message (lambda () (mail/store:thread-message-ids "1" #f))))
    (options:unset! mail/store:notmuch-program)))

(test "a read that is cancelled ends notmuch"
  (let ([path (mail-test/maildir:home "bin" "notmuch-slow")] [id (mail/store:thread-id (mail-test/maildir:thread-of "id:good@x"))])
    (mail-test/maildir:write-file! path
      (format "#!/bin/sh\nif [ \"$1\" = show ]; then touch ~a; exec sleep 600; else exec notmuch \"$@\"; fi\n" (mail-test/maildir:home "reading")))
    (mail-test/maildir:run! "chmod" "+x" path)
    (options:set! mail/store:notmuch-program path)
    (let ([reading (spawn-task (lambda (restore) (mail-test/maildir:thread-messages id #f)))])
      (test-runner:wait-until (lambda () (file-exists? (mail-test/maildir:home "reading"))))
      (cancel-task reading 'quit)
      (let-values ([(how reason) (join-task reading)])
        (check-equal? 'cancelled how))
      (test-runner:wait-until (lambda () (null? (processes:all)))))
    (options:unset! mail/store:notmuch-program)))

(test "messages too large to read at once are let go one by one"
  (let ([body (make-bytevector 2400000 1)] [read '()] [alive '()])
    (for-each
      (lambda (i) (arrive! (bytes (in-thread (format "big~a@x" i) (and (fx> i 0) "big0@x") i) "Content-Type: text/plain\n\n" body)))
      (iota 6))
    (mail/store:index!)
    (mail/store:read-messages (map (lambda (i) (format "big~a@x" i)) (iota 6))
      (lambda (message)
        (mail-test/memory:collect-all!)
        (set! alive (cons (length (filter (lambda (p) (not (bwp-object? (car p)))) read)) alive))
        (set! read (cons (weak-cons message #f) read))
        #t))
    (check-equal? 6 (length read))
    (check (for-all (lambda (n) (fx<= n 1)) alive))))

(define (long-headers id parent second kilobytes)
  (let-values ([(out done) (open-string-output-port)] [(line) (string-append (make-string 1000 #\s) "\n ")])
    (put-string out (format "From: Al <al@example.net>\nTo: jay@example.org\nMessage-ID: <~a>\nDate: Wed, 09 Dec 2026 00:00:0~a +0000\n" id second))
    (when parent (put-string out (format "References: <~a>\n" parent)))
    (put-string out "MIME-Version: 1.0\nSubject: ")
    (for-each (lambda (i) (put-string out line)) (iota kilobytes))
    (put-string out "end\nContent-Type: multipart/mixed; boundary=b\n\n--b\nContent-Type: text/plain\n\nshort\n--b\n")
    (put-string out (string-append "Content-Type: application/pdf; name=\"" (make-string 5000 #\n) ".pdf\"\n\nx\n--b--\n"))
    (done)))

(test "headers too long to read at once are read in turn, and what is kept of a message holds only the start of each"
  (for-each (lambda (i) (arrive! (long-headers (format "long~a@x" i) (and (fx> i 0) "long0@x") i 5500))) (iota 4))
  (mail/store:index!)
  (let ([kept '()] [ids (map (lambda (i) (format "long~a@x" i)) (iota 4))])
    (define (longest m)
      (apply max (append (map (lambda (name) (string-length (or (mail/store:message-header m name) ""))) '("From" "To" "Cc" "Subject"))
                         (map (lambda (p) (string-length (or (mail/store:part-file-name p) ""))) (all-parts m)))))
    (mail/store:read-messages ids
      (lambda (m)
        (check (> (string-length (mail/store:message-header m "Subject")) 5000000))
        (set! kept (cons (longest (mail/store:without-text m)) kept))
        #t))
    (check-equal? '(1000 1000 1000 1000) kept)
    (let ([light (mail/store:messages ids)])
      (check-equal? ids (ids-of light))
      (check-equal? '(1000 1000 1000 1000) (map longest light)))))

(test "messages whose headers alone are too long to read give their tags and files, and are too large to show"
  (let ([ids '("longer0@x" "longer1@x" "longer2@x" "longer3@x")] [read '()])
    (for-each (lambda (id i) (arrive! (long-headers id (and (fx> i 0) "longer0@x") i 17500))) ids (iota 4))
    (mail/store:index!)
    (mail/store:tag! ids '("+odd"))
    (mail/store:read-messages ids (lambda (m) (set! read (cons m read)) #t))
    (check-equal? (map (lambda (id) (list id #t '("odd") 1 #f)) (append ids ids))
      (map (lambda (m)
             (list (mail/store:message-id m) (mail/store:message-too-large? m) (mail/store:message-tags m)
                   (length (mail/store:message-files m)) (mail/store:message-header m "Subject")))
           (append (reverse read) (mail/store:messages ids))))
    (check-equal? '() (mail/store:messages '("none@x")))))
