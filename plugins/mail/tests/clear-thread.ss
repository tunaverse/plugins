(import (tuna) (test) (test-runner) (test-user) (options) (tables) (buffers) (views) (layout) (layout-split) (commands) (echo-area)
        (mail) (mail store) (mail sync) (mail list) (mail view) (mail-test maildir) (mail-test screens))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(options:set! mail/sync:command #f)

(define now (time-second (current-time)))

(define (add! id subject age . more)
  (mail-test/maildir:add-message! "purelymail/INBOX" (apply mail-test/screens:letter id id subject (- now age) more)))

(define (reply-to id) (cons "In-Reply-To" (format "<~a>" id)))

(for-each (lambda (n) (add! (format "b~a" n) (format "Bill ~a" n) (* 600 n))) (iota 6))
(add! "b2r" "Re: Bill 2" 1190 (reply-to "b2"))
(add! "b2s" "Re: Bill 2" 1180 (reply-to "b2r"))
(mail-test/maildir:notmuch "new")
(mail:mail)

(define (folders id) (mail-test/maildir:message-folders id))

(define (settled!) (mail/list:refresh! (mail-test/screens:shown)) (test-user:settle))

(define (tags id) (mail-test/maildir:message-tags id))

(define (in? folder . ids) (for-all (lambda (id) (equal? (list (string-append "purelymail/" folder)) (folders id))) ids))

(define (thread-name n) (format "*mail: Bill ~a*" n))

(define (inbox-lines) (mail-test/screens:lines-of (buffers:find "*mail: inbox*")))

(define (senders) (map (lambda (h) (let loop ([i 0]) (if (char=? #\space (string-ref h i)) (substring h 0 i) (loop (fx+ i 1))))) (mail-test/screens:headings)))

(test "a in a thread archives it whole and opens the next, and a again that one"
  (mail-test/screens:open-thread! "Bill 0")
  (test-user:press! "a a")
  (mail-test/screens:wait-until (lambda () (and (equal? (thread-name 2) (mail-test/screens:shown-name)) (in? "Archive" "b0" "b1"))))
  (check-equal? #f (buffers:find (thread-name 0)))
  (check (in? "INBOX" "b2" "b2r" "b2s"))
  (mail-test/screens:press-until! "a" (lambda () (in? "Archive" "b2" "b2r" "b2s")))
  (check-equal? (thread-name 3) (mail-test/screens:shown-name)))

(test "C-/ in a thread takes back the last act, wherever it was made, and the list's point goes to its row"
  (mail-test/screens:press-until! "C-/" (lambda () (in? "INBOX" "b2" "b2r" "b2s")))
  (mail-test/screens:wait-until (lambda () (member "b2, b2r, b2s Bill 2" (inbox-lines))))
  (check-equal? (thread-name 3) (mail-test/screens:shown-name))
  (test-user:settle)
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*")
  (check-equal? "b2, b2r, b2s Bill 2" (mail-test/screens:line-at-point))
  (test-user:press! "C-/ C-/")
  (mail-test/screens:wait-until (lambda () (equal? "b0 Bill 0" (mail-test/screens:line-at-point))))
  (check (in? "INBOX" "b0" "b1")))

(test "D deletes the message at point, which leaves the thread, and point goes on to the next"
  (mail-test/screens:open-thread! "Bill 2")
  (check-equal? '("b2" "b2r" "b2s") (senders))
  (test-user:press! "C-u 9 p")
  (mail-test/screens:press-until! "D D" (lambda () (equal? '("b2s") (senders))))
  (check-equal? "Deleted 1 message" (echo-area:current-message))
  (check (in? "Trash" "b2" "b2r"))
  (check (in? "INBOX" "b2s"))
  (check (mail-test/maildir:contains? (mail-test/screens:heading-at-point) "b2s"))
  (test-user:press! "C-/ C-/")
  (mail-test/screens:wait-until (lambda () (equal? '("b2" "b2r" "b2s") (senders)))))

(test "D on a thread's only message deletes the thread and opens the next"
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*")
  (mail-test/screens:open-thread! "Bill 3")
  (mail-test/screens:press-until-shown! "D" (thread-name 4))
  (mail-test/screens:wait-until (lambda () (in? "Trash" "b3")))
  (check-equal? "Deleted 1 thread" (echo-area:current-message))
  (mail-test/screens:press-until! "C-/" (lambda () (in? "INBOX" "b3")))
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*")
  (mail-test/screens:wait-until (lambda () (member "b2, b2r, b2s Bill 2" (inbox-lines))))
  (test-user:settle)
  (mail-test/screens:open-thread! "Bill 2"))

(test "D on a message that has gone since says so"
  (let ([path (mail-test/maildir:file-in "purelymail/INBOX" "b2")])
    (test-user:press! "C-u 9 p")
    (rename-file path (mail-test/maildir:home "aside"))
    (mail-test/screens:press-until-said! "D" "This message is no longer here")
    (mail-test/screens:wait-until (lambda () (equal? '("b2r" "b2s") (senders))))
    (rename-file (mail-test/maildir:home "aside") path)
    (mail-test/screens:press-until! "g" (lambda () (equal? '("b2" "b2r" "b2s") (senders))))))

(test "a message that arrives after the thread was read is not archived with it"
  (let ([held #f])
    (define (hold next id hidden?)
      (suspend (lambda (resume) (set! held resume)))
      (next id hidden?))
    (advice-add! mail/store:thread-message-ids hold)
    (add! "b2t" "Re: Bill 2" 5 (reply-to "b2s"))
    (mail/store:index!)
    (test-runner:wait-until (lambda () held))
    (advice-remove! mail/store:thread-message-ids hold)
    (test-user:press! "a")
    (held void)
    (mail-test/screens:wait-until (lambda () (in? "Archive" "b2" "b2r" "b2s"))))
  (check (in? "INBOX" "b2t"))
  (mail-test/screens:wait-until (lambda () (member "b2t, b2, b2r, b2s Bill 2" (inbox-lines))))
  (mail/store:undo)
  (delete-file (mail-test/maildir:file-in "purelymail/INBOX" "b2t") #t)
  (mail/store:index!))

(test "u and * act on the message at point, which stays unread when point stays in it"
  (mail-test/screens:press-until-shown! "j i" "*mail: inbox*")
  (mail-test/screens:open-thread! "Bill 2")
  (test-user:press! "C-u 9 p")
  (mail-test/screens:wait-until (lambda () (not (member "unread" (tags "b2")))))
  (mail/store:tag! '("b2r" "b2s") '("-unread"))
  (mail-test/screens:press-until-said! "u" "Marked 1 message unread")
  (test-user:settle)
  (check-equal? '(("unread") () ()) (map tags '("b2" "b2r" "b2s")))
  (mail-test/screens:press-until-said! "u" "Marked 1 message read")
  (mail-test/screens:press-until-said! "*" "Starred 1 message")
  (check-equal? '(("flagged") () ()) (map tags '("b2" "b2r" "b2s")))
  (test-user:press! "+")
  (test-user:type! "bills")
  (mail-test/screens:press-until-said! "RET" "Tagged 1 thread +bills")
  (check-equal? '(("bills" "flagged") ("bills") ("bills")) (map tags '("b2" "b2r" "b2s"))))

(test "C-u a in an archived thread, and on its row, brings it back without its spam and deleted messages"
  (for-each
    (lambda (folder id . more)
      (mail-test/maildir:add-message! folder (apply mail-test/screens:letter id id "Mixed" (- now 80000) more)))
    '("purelymail/Archive" "purelymail/Junk" "purelymail/Trash") '("x1" "x2" "x3")
    (list (cons "X-None" "1") (reply-to "x1") (reply-to "x1")))
  (mail/store:index!)
  (mail-test/screens:press-until-shown! "j a" "*mail: all mail*")
  (mail-test/screens:open-thread! "Mixed")
  (check-equal? '("x1") (senders))
  (mail-test/screens:press-until-said! "C-u a" "Moved 1 thread to the inbox")
  (check (in? "INBOX" "x1"))
  (check (in? "Junk" "x2"))
  (check (in? "Trash" "x3"))
  (mail/store:undo)
  (mail-test/screens:press-until-shown! "j a" "*mail: all mail*")
  (mail-test/screens:goto! "Mixed")
  (check-equal? '("x1" "x2" "x3") (list-sort string<? (mail/store:thread-ids (mail/list:thread-at (mail-test/screens:view)))))
  (mail-test/screens:press-until-said! "C-u a" "Moved 1 thread to the inbox")
  (check (in? "INBOX" "x1"))
  (check (in? "Junk" "x2"))
  (check (in? "Trash" "x3"))
  (mail-test/screens:press-until-shown! "j i" "*mail: inbox*")
  (test-user:settle)
  (mail-test/screens:open-thread! "Bill 2"))

(test "the messages behind Show more are archived with the thread"
  (let ([show? #f])
    (for-each (lambda (n) (add! (format "c~a" n) "Chain" (- 90000 n) (reply-to (format "c~a" (- n 1))))) (iota 130))
    (mail/store:index!)
    (mail-test/screens:press-until-shown! "q" "*mail: inbox*")
    (mail-test/screens:wait-until (lambda () (exists (lambda (l) (mail-test/maildir:contains? l "Chain")) (mail-test/screens:lines))))
    (mail-test/screens:open-thread! "Chain")
    (check-equal? "30 older messages. Show more" (cadr (mail-test/screens:lines)))
    (test-user:press! "a")
    (mail-test/screens:wait-until (lambda () (string=? "130" (mail-test/maildir:notmuch-line "count" "folder:purelymail/Archive and subject:chain"))))))

(define (open! subject)
  (unless (equal? "*mail: inbox*" (mail-test/screens:shown-name)) (mail:mail))
  (test-user:settle)
  (mail-test/screens:open-thread! subject))

(test "with mail:after-triage list, the list shows after an act in a thread, and so it does after the last thread"
  (options:set! mail:after-triage 'list)
  (open! "Bill 0")
  (mail-test/screens:press-until-shown! "d" "*mail: inbox*")
  (check-equal? "b1 Bill 1" (mail-test/screens:line-at-point))
  (mail-test/screens:wait-until (lambda () (in? "Trash" "b0")))
  (check-equal? #f (buffers:find (thread-name 0)))
  (options:unset! mail:after-triage)
  (test-user:press! "M->")
  (let ([last (car (reverse (mail-test/screens:lines)))])
    (test-user:press! "p n RET")
    (mail-test/screens:wait-until mail-test/screens:thread?)
    (mail-test/screens:press-until-shown! "a" "*mail: inbox*")
    (check-equal? #f (member last (mail-test/screens:lines)))))

(test "a thread beside its list is replaced by the next, and the list's point follows"
  (mail-test/screens:goto! "Bill 1")
  (mail-test/screens:press-until! "o" (lambda () (equal? (thread-name 1) (mail-test/screens:shown-name))))
  (mail-test/screens:press-until! "!" (lambda () (equal? (thread-name 2) (mail-test/screens:shown-name))))
  (mail-test/screens:wait-until (lambda () (in? "Junk" "b1")))
  (check (pair? (views:showing (buffers:find "*mail: inbox*"))))
  (check-equal? #f (exists (lambda (l) (mail-test/maildir:contains? l "Bill 1")) (inbox-lines))))

(test "M-x offers these commands only where they act"
  (let ([modes-of (lambda (command) (tables:ref commands:command-modes command #f))])
    (check (for-all (lambda (c) (equal? (list mail/list:mode mail/view:mode) (modes-of c)))
                    (list mail:archive mail:delete mail:mark-spam mail:toggle-unread mail:toggle-star mail:add-tag mail:remove-tag)))
    (check-equal? (list mail/view:mode) (modes-of mail:delete-message))
    (check (memq mail/view:raw-mode (modes-of mail:undo)))))
