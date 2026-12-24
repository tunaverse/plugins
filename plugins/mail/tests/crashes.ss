#!tuna
(import (tuna) (test) (test-runner) (mail-test maildir) (mail-test sending))

(mail-test/maildir:require-programs! '("msmtp" "python3" "notmuch"))

(define server (mail-test/sending:start! "crashes" "ok"))

;; What the next start finds and does: the states of the outbox's items,
;; the state of the one that names the draft, whether the draft is there,
;; and how many copies are in the sent folder.
(define (killed-at point sends expected) (account-killed-at "purelymail" "jay@example.org" point sends expected))

(define (account-killed-at account address point sends expected)
  (test (format "Tuna killed ~a, sending from ~a: the message is sent ~a, and is in the outbox, the draft or the sent folder" point account
          (if (fx= sends 1) "once" "not at all"))
    (let ([home (mail-test/maildir:home "crashes" account (list->string (map (lambda (c) (if (char=? c #\space) #\- c)) (string->list point))))]
          [before (mail-test/sending:sessions server)])
      (mail-test/maildir:write-file! (string-append home "/point") (format "~s" (list account address point)))
      (mail-test/maildir:write-file! (string-append home "/expected") (format "~s" expected))
      (mail-test/sending:write-msmtprc! (list (list "work" address (mail-test/sending:port server))) home)
      (let-values ([(status errors) (test-runner:run-file "crashes/sending.ss" home)])
        (check-equal? 137 status))
      (let-values ([(status errors) (test-runner:run-file "crashes/after.ss" home)])
        (check-equal? 0 status)
        (check-equal? "" errors))
      (check-equal? sends (fx- (mail-test/sending:sessions server) before)))))

(killed-at "once the message is written" 0 '(() #f #t 0))
(killed-at "once it is queued" 1 '(() #f #f 1))
(killed-at "before it is sent" 0 '((unknown) unknown #t 0))
(killed-at "once the server has it" 1 '((unknown) unknown #t 0))
(killed-at "once that is written" 1 '((accepted) accepted #f 0))
(killed-at "once its copy is filed" 1 '((accepted) accepted #f 1))
(killed-at "once the copy is written down" 1 '(() #f #f 1))
(killed-at "with half its draft deleted" 1 '(() #f #f 1))
(killed-at "once its draft is deleted" 1 '(() #f #f 1))
(killed-at "with half its item deleted" 1 '(() #f #f 1))

;; Gmail's server files the copy, so nothing is left to file.
(account-killed-at "personal-gmail" "me@gmail.com" "once that is written" 1 '(() #f #f 0))

(test "a message Tuna was still uploading when it ended is never taken by the server as whole"
  (let ([home (mail-test/maildir:home "uploading")] [server (mail-test/sending:start! "uploading" "gateupload")])
    (mail-test/maildir:run! "mkdir" "-p" home)
    (mail-test/sending:write-msmtprc! (list (list "gmail" "me@gmail.com" (mail-test/sending:port server))) home)
    (let-values ([(status errors) (test-runner:run-file "crashes/uploading.ss" home)])
      (check-equal? 137 status))
    (mail-test/sending:release! server 0)
    (let ([sent (string-length (mail-test/sending:data server 0))])
      (check (or (not (mail-test/sending:whole? server 0)) (fx>= sent 16000000))))
    (mail-test/sending:stop! server)))

(mail-test/sending:stop! server)
