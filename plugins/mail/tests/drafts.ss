#!tuna
(import (tuna) (test) (test-runner) (tables) (options) (processes) (only (store) try-lock-file! unlock! lock-mode)
        (mail store) (mail disk) (mail send) (mail-test maildir) (mail-test sending))

(mail-test/maildir:require-programs! '("msmtp" "python3" "notmuch"))
(mail-test/maildir:sample!)
(mail-test/maildir:hear!)

(define work (tables:ref mail/store:accounts "purelymail"))

(define outbox (mail-test/maildir:home ".local" "share" "tuna" "mail" "outbox"))

(define (outbox-file item extension) (string-append outbox "/" (mail/send:item-id item) extension))

(define (use-server! name . modes)
  (let ([server (apply mail-test/sending:start! name modes)])
    (mail-test/sending:write-msmtprc! (list (list "work" "jay@example.org" (mail-test/sending:port server))))
    server))

(define (message id . more)
  (apply mail-test/sending:message (string-append id "@example.org") "jay@example.org" "alice@example.org" more))

(define (send draft bytes) (mail/send:submit work bytes "jay@example.org" '("alice@example.org") #f draft))

(define (raised-message thunk)
  (guard (c [(message-condition? c) (condition-message c)]) (thunk) #f))

(define (draft-state draft)
  (let ([item (mail/send:draft-item draft)]) (and item (mail/send:item-state item))))

(define (outbox-files) (if (file-exists? outbox) (directory-list outbox) '()))

(define (with-advice procedure advice thunk)
  (advice-add! procedure advice)
  (guard (c [#t (advice-remove! procedure advice) (raise c)])
    (thunk))
  (advice-remove! procedure advice))

(test "a draft stays until the server has its message, is named by its item till then, and goes before the item"
  (let* ([server (use-server! "goes" "gate")] [draft (mail-test/sending:make-draft! "goes")] [there-at-last? 'not-asked]
         [elsewhere (mail-test/maildir:home "elsewhere")])
    (mail-test/maildir:write-file! (string-append elsewhere "/kept.txt") "kept")
    (mail-test/maildir:run! "ln" "-s" elsewhere (string-append draft "/link"))
    (mail-test/maildir:write-file! (string-append draft "/folder/inner.txt") "x")
    (check-equal? #f (mail/send:draft-item draft))
    (with-advice mail/send:%delete-files!
      (lambda (next item) (set! there-at-last? (file-exists? draft)) (next item))
      (lambda ()
        (let ([item (send draft (message "goes"))])
          (check-equal? draft (mail/send:item-draft item))
          (mail-test/sending:wait-until-held! server 0)
          (check-equal? 'submitting (draft-state draft))
          (check (file-exists? (string-append draft "/draft.tunamail")))
          (mail-test/sending:release! server 0)
          (check-equal? 'accepted (mail-test/sending:outcome item)))))
    (check-equal? #f there-at-last?)
    (check-equal? #f (file-exists? draft))
    (check-equal? #f (mail/send:draft-item draft))
    (check (file-exists? (string-append elsewhere "/kept.txt")))
    (check-equal? '() (outbox-files))
    (mail-test/sending:stop! server)))

(test "a failed draft is edited and sent again: the server gets the edited text once, and the old item is cancelled"
  (let* ([server (use-server! "edited" "rcpt550" "ok")] [draft (mail-test/sending:make-draft! "edited")]
         [first (send draft (message "edited"))])
    (check-equal? 'failed (mail-test/sending:outcome first))
    (check (file-exists? draft))
    (let ([old (mail/send:draft-item draft)])
      (check (eq? first old))
      (let ([second (send draft (message "edited" (cons "X-Text" "edited")))])
        (mail/send:cancel old)
        (check-equal? 'accepted (mail-test/sending:outcome second))))
    (check (mail-test/maildir:contains? (mail-test/sending:data server 1) "X-Text: edited"))
    (check-equal? 2 (mail-test/sending:sessions server))
    (check-equal? '() (mail/send:items))
    (check-equal? #f (file-exists? draft))
    (mail-test/sending:stop! server)))

(test "of two items of a draft, the one that may have gone out is told, whichever is newer"
  (let* ([server (use-server! "two-items" "dropafterdata" "rcpt550")] [draft (mail-test/sending:make-draft! "two-items")]
         [first (send draft (message "two-items"))])
    (check-equal? 'unknown (mail-test/sending:outcome first))
    (let ([second (send draft (message "two-items"))])
      (check-equal? 'failed (mail-test/sending:outcome second))
      (check (eq? first (mail/send:draft-item draft)))
      (mail/send:cancel first)
      (check (eq? second (mail/send:draft-item draft)))
      (mail/send:cancel second)
      (check-equal? #f (mail/send:draft-item draft)))
    (check (file-exists? draft))
    (mail-test/sending:stop! server)))

(test "a draft whose copy is not filed goes all the same, and its item says it was sent"
  (let* ([server (use-server! "unfiled" "ok")] [draft (mail-test/sending:make-draft! "unfiled")])
    (with-advice mail/store:insert! (lambda (next . arguments) (error 'test "no\x1b; \x202e;room"))
      (lambda ()
        (let ([item (send draft (message "unfiled"))])
          (check-equal? 'accepted (mail-test/sending:outcome item))
          (check-equal? "its copy is not in Sent: no room" (mail/send:item-error item))
          (check-equal? #f (file-exists? draft))
          (check (eq? item (mail/send:draft-item draft))))))
    (mail/send:retry (car (mail/send:items)))
    (check-equal? '("purelymail/Sent") (mail-test/maildir:message-folders "unfiled@example.org"))
    (check-equal? 1 (mail-test/sending:sessions server))
    (mail-test/sending:stop! server)))

(test "a draft saved after its message was made stays when the message is sent, free of its item, its copy filed or not"
  (let ([server (use-server! "changed-since" "gate" "ok")] [draft (mail-test/sending:make-draft! "since")])
    (define (save!) (mail-test/maildir:write-file! (string-append draft "/draft.tunamail") "Subject: since\n\nLater\n"))
    (check-equal? "since" (mail/send:message-name draft))
    (let ([item (send draft (message "since1"))])
      (mail-test/sending:wait-until-held! server 0)
      (check-equal? #f (mail/send:draft-changed? item))
      (save!)
      (check (mail/send:draft-changed? item))
      (mail-test/sending:release! server 0)
      (check-equal? 'accepted (mail-test/sending:outcome item)))
    (check-equal? '(#t #f () ())
      (list (file-exists? draft) (mail/send:draft-item draft) (mail/send:items) (outbox-files)))
    (check (mail-test/maildir:starts-with? (mail/send:message-name draft) "since."))
    (with-advice mail/store:insert! (lambda (next . arguments) (error 'test "no room"))
      (lambda ()
        (let ([saved (mail/send:draft-saved draft)])
          (mail-test/maildir:run! "touch" "-d" "2020-01-01" (string-append draft "/draft.tunamail"))
          (let ([item (mail/send:submit work (message "since2") "jay@example.org" '("alice@example.org") #f draft saved)])
            (check-equal? 'accepted (mail-test/sending:outcome item))
            (check-equal? '(#t #f #f "its copy is not in Sent: no room")
              (list (file-exists? draft) (mail/send:item-draft item) (mail/send:draft-item draft) (mail/send:item-error item)))))))
    (mail/send:retry (car (mail/send:items)))
    (check-equal? '(#t ()) (list (file-exists? draft) (mail/send:items)))
    (mail/send:delete-draft! draft)
    (mail-test/sending:stop! server)))

(test "a draft that cannot be deleted keeps its item, which says it was sent and why the draft is there, until it can"
  (let* ([server (use-server! "stuck" "ok")] [draft (mail-test/sending:make-draft! "stuck")])
    (mail-test/maildir:run! "chmod" "500" draft)
    (mail-test/maildir:forget-said!)
    (let ([item (send draft (message "stuck"))])
      (define (check-stuck said)
        (check-equal? 'accepted (draft-state draft))
        (check (mail-test/maildir:starts-with? (mail/send:item-error item) "its draft was not deleted: "))
        (check (mail-test/maildir:contains? (mail/send:item-error item) "permission denied"))
        (check-equal? (append said (list (string-append "Mail sent; " (mail/send:item-error item)))) (mail-test/maildir:said))
        (mail-test/maildir:forget-said!)
        (check-equal? 1 (length (mail-test/maildir:files-in "purelymail/Sent" "stuck@example.org"))))
      (mail-test/sending:outcome item)
      (check-stuck '("Sending mail…"))
      (mail/send:retry item)
      (check-stuck '())
      (mail-test/maildir:run! "chmod" "700" draft)
      (mail/send:retry item)
      (check-equal? '("Deleted the sent mail's draft") (mail-test/maildir:said))
      (check-equal? '(#f ()) (list (file-exists? draft) (mail/send:items)))
      (check-equal? 1 (length (mail-test/maildir:files-in "purelymail/Sent" "stuck@example.org"))))
    (mail-test/sending:stop! server)))

(test "submit takes only a draft that is there, in the drafts' folder, and writes nothing otherwise"
  (let ([draft (mail-test/sending:make-draft! "refused")])
    (for-each
      (lambda (wrong) (check-equal? "not a folder in mail/send:drafts-folder" (raised-message (lambda () (send wrong (message "refused"))))))
      (list "refused" (mail-test/maildir:home) (string-append mail/send:drafts-folder "/..") (string-append mail/send:drafts-folder "/")
            (string-append draft "/photo.png") 'refused))
    (mail-test/maildir:run! "rm" "-r" draft)
    (mail-test/maildir:run! "ln" "-s" (mail-test/maildir:home) draft)
    (check-equal? "This draft is no longer here" (raised-message (lambda () (send draft (message "refused")))))
    (delete-file draft)
    (check-equal? "This draft is no longer here" (raised-message (lambda () (send draft (message "refused")))))
    (check-equal? '(() ()) (list (mail/send:items) (outbox-files)))))

(define rlimit-fsize 1)
(define sigxfsz 25)
(define sig-ign 1)
(define c-getrlimit (begin (load-shared-object #f) (foreign-procedure "getrlimit" (int u8*) int)))
(define c-setrlimit (foreign-procedure "setrlimit" (int u8*) int))
(define c-signal (foreign-procedure "signal" (int uptr) uptr))

;; A file size limit makes a write fail part way, as a full disk does;
;; with SIGXFSZ ignored, write(2) returns EFBIG rather than ending Tuna.
(define (with-no-room thunk)
  (let ([saved (make-bytevector 16)] [limited (make-bytevector 16)])
    (assert (zero? (c-getrlimit rlimit-fsize saved)))
    (bytevector-u64-native-set! limited 0 100)
    (bytevector-u64-native-set! limited 8 (bytevector-u64-native-ref saved 8))
    (let ([handler (c-signal sigxfsz sig-ign)])
      (assert (zero? (c-setrlimit rlimit-fsize limited)))
      (let ([result (guard (c [#t c]) (thunk))])
        (c-setrlimit rlimit-fsize saved)
        (c-signal sigxfsz handler)
        result))))

(test "a disk with no room for the message, or for its state, fails submit, sends nothing and leaves the draft alone"
  (let ([draft (mail-test/sending:make-draft! "no-room")])
    (check (i/o-error? (with-no-room (lambda () (send draft (message "no-room"))))))
    (check-equal? '(() ()) (list (mail/send:items) (outbox-files)))
    (with-advice mail/disk:write-file!
      (lambda (next path bytes) (if (string=? (path-extension path) "ss") (error 'test "no room") (next path bytes)))
      (lambda () (check-equal? "no room" (raised-message (lambda () (send draft (message "no-room")))))))
    (check-equal? '(() ()) (list (mail/send:items) (outbox-files)))
    (check-equal? #f (mail/send:draft-item draft))
    (check (file-exists? draft))
    (mail-test/maildir:run! "rm" "-r" draft)))

(define (with-no-room-after state-text thunk)
  (let ([full? #f])
    (with-advice mail/disk:write-file!
      (lambda (next path bytes)
        (when (mail-test/maildir:contains? (utf8->string bytes) state-text) (set! full? #t))
        (if full? (error 'test "no room") (next path bytes)))
      thunk)))

(define (send-to-full-disk bytes draft)
  (let ([item #f])
    (test-runner:reports-during
      (lambda ()
        (with-no-room-after "(state . submitting)"
          (lambda ()
            (set! item (send draft bytes))
            (check-equal? 'failed (mail-test/sending:outcome item))
            (check-equal? "the outbox cannot be written: no room" (mail/send:item-error item))))))
    item))

(test "a disk that fills before a message is sent: it is not sent, and its draft alone is left, so no restart sends it"
  (let* ([server (use-server! "full-before" "ok")] [draft (mail-test/sending:make-draft! "full-before")])
    (mail-test/maildir:forget-said!)
    (send-to-full-disk (message "full-before") draft)
    (check-equal? '("Could not send mail: the outbox cannot be written: no room") (mail-test/maildir:said))
    (check-equal? '(() () #t #f) (list (mail/send:items) (outbox-files) (file-exists? draft) (mail/send:draft-item draft)))
    (check-equal? 0 (mail-test/sending:sessions server))
    (check-equal? 'accepted (mail-test/sending:outcome (send draft (message "full-before"))))
    (check-equal? 1 (mail-test/sending:sessions server))
    (mail-test/sending:stop! server)))

(test "a disk that fills before a message with no draft, or whose draft has gone, is sent: it stays, failed, and goes out once when tried again"
  (let* ([server (use-server! "full-draftless" "ok")] [draft (mail-test/sending:make-draft! "full-gone")])
    (define (check-kept item sends)
      (check-equal? (list (list item) sends) (list (mail/send:items) (mail-test/sending:sessions server)))
      (mail/send:retry item)
      (check-equal? 'accepted (mail-test/sending:outcome item))
      (check-equal? (fx+ sends 1) (mail-test/sending:sessions server)))
    (check-kept (send-to-full-disk (message "full-draftless") #f) 0)
    (let ([delete-first (lambda (next item lock) (mail-test/maildir:run! "rm" "-r" draft) (next item lock))])
      (advice-add! mail/send:%send! delete-first)
      (let ([item (send-to-full-disk (message "full-gone") draft)])
        (advice-remove! mail/send:%send! delete-first)
        (check-kept item 1)))
    (mail-test/sending:stop! server)))

(test "a disk that fills while a message is sent: what the server said is still known, and written at the next try"
  (let* ([server (use-server! "full-during" "rcpt550" "rcpt550")] [draft (mail-test/sending:make-draft! "full-during")] [item #f])
    (define (written? text) (mail-test/maildir:contains? (utf8->string (mail-test/maildir:read-file (outbox-file item ".ss"))) text))
    (test-runner:reports-during
      (lambda ()
        (with-no-room-after "(state . failed)"
          (lambda ()
            (set! item (send draft (message "full-during")))
            (check-equal? 'failed (mail-test/sending:outcome item)))))
      1)
    (check (written? "(state . submitting)"))
    (check-equal? 'failed (draft-state draft))
    (mail/send:retry item)
    (check-equal? 'failed (mail-test/sending:outcome item))
    (check (written? "(state . failed)"))
    (mail/send:cancel item)
    (mail-test/sending:stop! server)))

(test "a disk that fills once the server has the message: it is sent, filed, and leaves neither a draft nor an item"
  (let* ([server (use-server! "full-after" "ok")] [draft (mail-test/sending:make-draft! "full-after")] [item #f])
    (test-runner:reports-during
      (lambda ()
        (with-no-room-after "(state . accepted)"
          (lambda ()
            (set! item (send draft (message "full-after")))
            (check-equal? 'accepted (mail-test/sending:outcome item)))))
      1)
    (check-equal? '(() () #f) (list (mail/send:items) (outbox-files) (file-exists? draft)))
    (check-equal? '("purelymail/Sent") (mail-test/maildir:message-folders "full-after@example.org"))
    (mail-test/sending:stop! server)))

(define (failed-item draft id)
  (let* ([server (use-server! id "rcpt550")] [item (send draft (message id))])
    (check-equal? 'failed (mail-test/sending:outcome item))
    (mail-test/sending:stop! server)
    item))

(test "an item another holds is told as being sent, whatever its file says"
  (let* ([draft (mail-test/sending:make-draft! "held")] [item (failed-item draft "held")]
         [lock (try-lock-file! (outbox-file item ".lock") (lock-mode exclusive))])
    (check-equal? 'submitting (draft-state draft))
    (check-equal? 'failed (mail/send:item-state item))
    (check-equal? "This message is being sent" (raised-message (lambda () (mail/send:retry item))))
    (unlock! lock)
    (check-equal? 'failed (draft-state draft))
    (mail/send:cancel item)))

(test "lookups of a draft at once each tell its item's state, and stop neither a retry nor a cancel"
  (let* ([draft (mail-test/sending:make-draft! "at-once")] [item (failed-item draft "at-once")]
         [look (lambda () (spawn-task (lambda (restore) (draft-state draft))))])
    (check-equal? '(failed failed failed failed) (map test-runner:join (list (look) (look) (look) (look))))
    (do ([i 0 (fx+ i 1)]) ((fx= i 10))
      (let ([looks (list (look) (look))])
        (draft-state draft)
        (check-equal? #f (raised-message (lambda () (mail/send:retry item))))
        (for-each test-runner:join looks)
        (check-equal? 'failed (mail-test/sending:outcome item))))
    (let ([looks (list (look) (look))])
      (draft-state draft)
      (check-equal? #f (raised-message (lambda () (mail/send:cancel item))))
      (for-each test-runner:join looks))))

;; What another Tuna does to an item is done to its files.
(define (elsewhere! item from to)
  (let* ([path (outbox-file item ".ss")] [text (utf8->string (mail-test/maildir:read-file path))])
    (mail-test/maildir:run! "sed" "-i.old" (format "s/~a/~a/" from to) path)
    (delete-file (string-append path ".old"))
    (check (not (string=? text (utf8->string (mail-test/maildir:read-file path)))))))

(test "a message another Tuna has tried since is not sent again unasked, nor cancelled once it was sent"
  (let* ([draft (mail-test/sending:make-draft! "changed")] [item (failed-item draft "changed")])
    (elsewhere! item "state \\. failed" "state . unknown")
    (check-equal? "This message may have been sent" (raised-message (lambda () (mail/send:retry item))))
    (check-equal? 'unknown (mail/send:item-state item))
    (elsewhere! item "state \\. unknown" "state . accepted")
    (check-equal? "This message has been sent" (raised-message (lambda () (mail/send:cancel item))))
    (check-equal? 'accepted (draft-state draft))
    (mail/send:cancel item)
    (check-equal? '() (outbox-files))))

(test "an item another Tuna made is found by its draft, joins the outbox and can be cancelled; one it left while sending may have been sent"
  (let* ([draft (mail-test/sending:make-draft! "theirs")] [item (failed-item draft "theirs")] [id "1700000000.000000001.1.0"])
    (for-each (lambda (extension) (mail-test/maildir:run! "cp" (outbox-file item extension) (string-append outbox "/" id extension)))
              '(".eml" ".ss"))
    (mail/send:cancel item)
    (mail-test/maildir:run! "sed" "-i.old" "s/state \\. failed/state . submitting/" (string-append outbox "/" id ".ss"))
    (delete-file (string-append outbox "/" id ".ss.old"))
    (check-equal? '() (mail/send:items))
    (let ([found (mail/send:draft-item draft)])
      (check-equal? (list id 'unknown "Tuna ended while it was being sent")
        (list (mail/send:item-id found) (mail/send:item-state found) (mail/send:item-error found)))
      (check-equal? (list found) (mail/send:items))
      (mail/send:cancel found))
    (check-equal? '(() ()) (list (mail/send:items) (outbox-files)))))

(test "an item that cannot be read makes a draft's state unknown, not free to send"
  (let ([draft (mail-test/sending:make-draft! "unreadable")] [path (string-append outbox "/1700000000.000000002.1.0")])
    (mail-test/maildir:write-file! (string-append path ".eml") (message "unreadable"))
    (mail-test/maildir:write-file! (string-append path ".ss") "((account . ")
    (check-equal? (format "~a.ss cannot be read, so whether this draft was sent is not known" path)
      (raised-message (lambda () (mail/send:draft-item draft))))
    (delete-file (string-append path ".ss"))
    (delete-file (string-append path ".eml"))
    (check-equal? #f (mail/send:draft-item draft))))
