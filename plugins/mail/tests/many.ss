#!tuna
(import (tuna) (test) (test-runner) (processes) (mail store) (mail-test maildir))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(mail-test/maildir:hear!)

;; Long ids, so the ids of all the threads make more than the 128 KiB
;; Linux allows one argument.
(define total 1500)

(define (bulk-id i)
  (format "bulk-~4,'0d-0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789@lists.example.org" i))

(let ([inbox (string-append (mail-test/maildir:mail-root) "/purelymail/INBOX/new/")])
  (do ([i 0 (fx+ i 1)]) ((fx= i total))
    (call-with-port (open-file-output-port (format "~abulk~a.lab" inbox i) (file-options no-fail) (buffer-mode block) (native-transcoder))
      (lambda (p)
        (put-string p (mail-test/maildir:simple-message (bulk-id i) "List <list@lists.example.org>" "jay@example.org"
                        (format "Bulk ~a" i) (format "Tue, 01 Dec 2026 12:~2,'0d:~2,'0d +0000" (fxquotient i 60) (fxremainder i 60))))))))
(mail-test/maildir:notmuch "new")

(test "a search gives at most as many threads as asked for, the newest"
  (let ([threads (mail/store:search "from:list@lists.example.org" 500 #f)])
    (check-equal? 500 (length threads))
    (check-equal? (format "Bulk ~a" (fx- total 1)) (mail/store:thread-subject (car threads)))
    (check-equal? (format "Bulk ~a" (fx- total 500)) (mail/store:thread-subject (car (last-pair threads))))))

(test "a change of tags sends the ids of thousands of messages in runs under the argument limit"
  (let ([ids (map bulk-id (iota total))])
    (mail/store:tag! ids '("+bulk"))
    (check-equal? total (mail/store:count "tag:bulk"))
    (mail/store:tag! ids '("-bulk"))
    (check-equal? 0 (mail/store:count "tag:bulk"))))

(test "triage acts on thousands of threads without asking, sending their ids in runs under the argument limit"
  (let* ([ids (map bulk-id (iota total))] [what (format "~a threads" total)] [in-order (list-sort string<? ids)])
    (check-equal? total (mail/store:archive ids what))
    (check-equal? (list (format "Archiving ~a messages…" total) (format "Archived ~a threads" total)) (mail-test/maildir:said))
    (check-equal? (number->string total)
      (mail-test/maildir:notmuch-line "count" "folder:purelymail/Archive and from:list@lists.example.org"))
    (check-equal? total (mail/store:toggle-flag ids what))
    (check-equal? (number->string total) (mail-test/maildir:notmuch-line "count" "tag:flagged and from:list@lists.example.org"))
    (check-equal? in-order (list-sort string<? (mail/store:undo)))
    (check-equal? in-order (list-sort string<? (mail/store:undo)))
    (check-equal? (number->string total)
      (mail-test/maildir:notmuch-line "count" "folder:purelymail/INBOX and not tag:flagged and from:list@lists.example.org"))))
