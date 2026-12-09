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

(test "search-each gives the receiver every thread in order, as notmuch prints them, and returns how many"
  (let ([seen '()])
    (check-equal? total (mail/store:search-each "from:list@lists.example.org" (lambda (t) (set! seen (cons (mail/store:thread-subject t) seen)))))
    (check-equal? total (length seen))
    (check-equal? (format "Bulk ~a" (fx- total 1)) (car (reverse seen)))))

(test "triage acts on thousands of threads without asking, sending their ids in runs under the argument limit"
  (let ([threads (mail/store:search "from:list@lists.example.org")])
    (check (> (apply + (map (lambda (t) (string-length (mail/store:thread-query t))) threads)) (* 128 1024)))
    (mail-test/maildir:point-at! threads)
    (let ([b (mail-test/maildir:list-buffer)])
      (mail/store:archive b)
      (check-equal? (format "Archived ~a threads" total) (mail-test/maildir:last-said))
      (check-equal? (number->string total)
        (mail-test/maildir:notmuch-line "count" "folder:purelymail/Archive and from:list@lists.example.org"))
      (mail/store:toggle-flag b)
      (check-equal? (number->string total) (mail-test/maildir:notmuch-line "count" "tag:flagged and from:list@lists.example.org"))
      (mail/store:undo b)
      (mail/store:undo b)
      (check-equal? (number->string total)
        (mail-test/maildir:notmuch-line "count" "folder:purelymail/INBOX and not tag:flagged and from:list@lists.example.org")))))
