#!tuna
(import (tuna) (test) (test-runner) (mail-test maildir) (mail-test sending))

(mail-test/maildir:require-programs! '("notmuch" "msmtp" "python3"))

(define server (mail-test/sending:start! "writing" "ok"))

;; What the next start finds: how many drafts here, in the Drafts folder and
;; in the sent folder hold the text, and how many drafts' folders there are.
(define (killed act point sends expected)
  (test (format "Tuna killed ~a, on its way to ~a: the text is ~a" point act
          (if (equal? expected '(0 0 0 0)) "in the message it came from, or was thrown away" "still there"))
    (let ([home (mail-test/maildir:home (list->string (map (lambda (c) (if (char=? c #\space) #\- c)) (string->list (format "~a ~a" act point)))))]
          [before (mail-test/sending:sessions server)])
      (mail-test/maildir:write-file! (string-append home "/point") (format "~s" (list act point)))
      (mail-test/maildir:write-file! (string-append home "/expected") (format "~s" expected))
      (mail-test/sending:write-msmtprc! (list (list "work" "jay@example.org" (mail-test/sending:port server))) home)
      (let-values ([(status errors) (test-runner:run-file "writing/acting.ss" home)])
        (check-equal? 137 status))
      (let-values ([(status errors) (test-runner:run-file "writing/after.ss" home)])
        (check-equal? 0 status)
        (check-equal? "" errors))
      (check-equal? sends (fx- (mail-test/sending:sessions server) before)))))

(killed 'send "before it is queued" 0 '(1 0 0 1))
(killed 'send "once it is queued" 1 '(0 0 1 0))
(killed 'put-away "before the copy is written" 0 '(1 0 0 1))
(killed 'put-away "once the copy is written" 0 '(1 1 0 1))
(killed 'put-away "before the draft goes" 0 '(1 1 0 1))
(killed 'put-away "with its text deleted" 0 '(0 1 0 0))
(killed 'discard "before the draft goes" 0 '(1 0 0 1))
(killed 'discard "with its text deleted" 0 '(0 0 0 0))
(killed 'edit "before the copy in Drafts goes" 0 '(1 1 0 1))
(killed 'edit "once its text is written" 0 '(1 1 0 1))
(killed 'forward "with a file written" 0 '(0 0 0 0))

(test "of two Tunas that send one draft at once, one does, and the other says so"
  (let ([home (mail-test/maildir:home "shared")] [server (mail-test/sending:start! "racing" "ok")])
    (mail-test/maildir:run! "mkdir" "-p" home)
    (mail-test/sending:write-msmtprc! (list (list "work" "jay@example.org" (mail-test/sending:port server))) home)
    (let ([first (spawn-task (lambda (restore) (test-runner:run-file "writing/holding.ss" home)))])
      (test-runner:wait-until (lambda () (file-exists? (string-append home "/held"))))
      (let-values ([(status errors) (test-runner:run-file "writing/refused.ss" home)])
        (check-equal? '(0 "") (list status errors)))
      (let-values ([(how results) (join-task first)])
        (check-equal? '(returned (0 "")) (list how results))))
    (check-equal? 1 (mail-test/sending:sessions server))
    (mail-test/sending:stop! server)))

(test "a draft never saved comes back after a kill, with its text and its undo history"
  (let ([home (mail-test/maildir:home "power")])
    (mail-test/maildir:run! "mkdir" "-p" home)
    (let-values ([(status errors) (test-runner:run-file "writing/typing.ss" home)])
      (check-equal? 137 status))
    (let-values ([(status errors) (test-runner:run-file "writing/typed.ss" home)])
      (check-equal? '(0 "") (list status errors)))))

(mail-test/sending:stop! server)
