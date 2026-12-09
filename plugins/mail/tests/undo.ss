(import (tuna) (test) (test-runner) (tables) (hooks) (options) (buffers) (mail store) (mail-test maildir))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(mail-test/maildir:hear!)

(define list-buffer (mail-test/maildir:list-buffer))

(define (thread query) (mail-test/maildir:thread-of query))

(define (at! . queries) (mail-test/maildir:point-at! (map thread queries)))

(define (folders id) (mail-test/maildir:message-folders id))

(define (tags id) (mail-test/maildir:message-tags id))

(define (file-in folder id)
  (find (lambda (f) (mail-test/maildir:contains? f (string-append "/" folder "/")))
        (mail-test/maildir:split-lines (mail-test/maildir:notmuch "search" "--output=files" "--exclude=false" (string-append "id:" id)))))

(define (raised-message thunk)
  (guard (c [(message-condition? c) (condition-message c)]) (thunk) 'no-raise))

(define (set-flags! path flags)
  (let* ([info (let loop ([i (fx- (string-length path) 3)]) (if (string=? (substring path i (fx+ i 3)) ":2,") i (loop (fx- i 1))))]
         [renamed (string-append (substring path 0 info) ":2," flags)])
    (rename-file path renamed)
    renamed))

(define (move-to! path folder)
  (mail-test/maildir:make-folder! folder)
  (rename-file path (string-append (mail-test/maildir:mail-root) "/" folder "/cur/" (path-last path))))

(test "undo of an archive brings each file still in the archive back, and keeps what a sync changed since"
  (at! "id:m3@example.se")
  (mail/store:archive list-buffer)
  (set-flags! (file-in "purelymail/Archive" "m3@example.se") "FRS")
  (mail/store:undo list-buffer)
  (check-equal? '("purelymail/INBOX") (folders "m3@example.se"))
  (check-equal? '("flagged" "replied") (tags "m3@example.se"))
  (check-equal? "Undid archive of 1 thread" (mail-test/maildir:last-said)))

(test "undo gives back only the tags the step changed, keeping a change another buffer made since"
  (at! "id:m4@shop.example")
  (mail/store:toggle-unread list-buffer)
  (check-equal? '() (tags "m4@shop.example"))
  (mail/store:tag! "id:m4@shop.example" '("+flagged"))
  (mail/store:undo list-buffer)
  (check-equal? '("flagged" "unread") (tags "m4@shop.example"))
  (check-equal? "Undid mark read of 1 thread" (mail-test/maildir:last-said))
  (mail/store:tag! "id:m4@shop.example" '("-flagged")))

(test "undo leaves a message the server moved on since in its new folder, and brings the others back"
  (at! "id:m4@shop.example" "id:m5@example.net")
  (mail/store:archive list-buffer)
  (move-to! (file-in "purelymail/Archive" "m4@shop.example") "purelymail/Receipts")
  (mail/store:undo list-buffer)
  (check-equal? '("purelymail/Receipts") (folders "m4@shop.example"))
  (check-equal? '("purelymail/INBOX") (folders "m5@example.net"))
  (check-equal? "Undid archive of 2 threads" (mail-test/maildir:last-said)))

(test "undo takes back one step a call, back to the buffer's first, then raises"
  (at! "id:m5@example.net")
  (mail/store:toggle-flag list-buffer)
  (mail/store:archive list-buffer)
  (mail/store:undo list-buffer)
  (check-equal? '("purelymail/INBOX") (folders "m5@example.net"))
  (check-equal? '("attachment" "flagged" "unread") (tags "m5@example.net"))
  (mail/store:undo list-buffer)
  (check-equal? '("attachment" "unread") (tags "m5@example.net"))
  (check-equal? "No further mail undo information" (raised-message (lambda () (mail/store:undo list-buffer)))))

(test "each buffer undoes only its own steps, and a killed buffer's history goes with it"
  (let ([other (buffers:make "*other list*" "")])
    (at! "id:m1@example.org")
    (mail/store:toggle-flag list-buffer)
    (check-equal? "No further mail undo information" (raised-message (lambda () (mail/store:undo other))))
    (buffers:kill! list-buffer)
    (let ([again (mail-test/maildir:list-buffer)])
      (check-equal? "No further mail undo information" (raised-message (lambda () (mail/store:undo again)))))
    (mail/store:tag! "id:m1@example.org" '("-flagged"))))

(define list-buffer-2 (mail-test/maildir:list-buffer))

(test "a file whose name changed after the step read it is found again by an index and moved; one that left the inbox is left"
  (at! "id:m6@example.net" "id:m7@example.net")
  (let ([renamed? #f])
    (advice-add! mail/store:%read-states
      (lambda (next ids)
        (let ([states (next ids)])
          (unless renamed?
            (set! renamed? #t)
            (set-flags! (file-in "purelymail/INBOX" "m6@example.net") "RS")
            (move-to! (file-in "purelymail/INBOX" "m7@example.net") "purelymail/Elsewhere"))
          states)))
    (mail/store:archive list-buffer-2)
    (check renamed?))
  (check-equal? "Archived 2 threads" (mail-test/maildir:last-said))
  (check-equal? '("purelymail/Archive") (folders "m6@example.net"))
  (check (mail-test/maildir:contains? (file-in "purelymail/Archive" "m6@example.net") ":2,RS"))
  (check-equal? '("purelymail/Elsewhere") (folders "m7@example.net")))

(test "a file renamed since the last index, before the step, is read after an index"
  (at! "id:m3@example.se")
  (set-flags! (file-in "purelymail/INBOX" "m3@example.se") "FRS")
  (mail/store:archive list-buffer-2)
  (check-equal? '("purelymail/Archive") (folders "m3@example.se")))

(test "a step that fails midway takes back what it did, says why, and records no step"
  (tables:set! mail/store:accounts "work" (mail/store:account [maildir "work"] [addresses "w@example.org"]))
  (for-each mail-test/maildir:make-folder! '("work/INBOX" "work/Archive"))
  (mail-test/maildir:add-message! "work/INBOX"
    (mail-test/maildir:simple-message "w1@example.org" "Boss <boss@example.org>" "w@example.org" "Work" "Tue, 08 Dec 2026 09:00:00 +0000"))
  (mail/store:index!)
  (mail-test/maildir:run! "chmod" "555" (string-append (mail-test/maildir:mail-root) "/work/Archive/cur"))
  (let ([fresh (buffers:make "*fresh list*" "")])
    (hooks:add! mail/store:thread-finders (lambda (b) (and (eq? b fresh) (list (thread "id:m1@example.org") (thread "id:w1@example.org")))))
    (mail/store:archive fresh)
    (check-equal? '("purelymail/INBOX") (folders "m1@example.org"))
    (check-equal? '("work/INBOX") (folders "w1@example.org"))
    (check (mail-test/maildir:contains? (mail-test/maildir:last-said) "Could not archive: "))
    (check-equal? "No further mail undo information" (raised-message (lambda () (mail/store:undo fresh)))))
  (mail-test/maildir:run! "chmod" "755" (string-append (mail-test/maildir:mail-root) "/work/Archive/cur")))
