#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (tables) (options) (buffers)
        (mail) (mail store) (mail accounts) (mail sync)
        (mail-test maildir) (mail-test server) (mail-test sending) (mail-test signing) (mail-test screens) (mail-test adding))

(mail-test/maildir:require-programs! '("notmuch" "mbsync" "msmtp" "curl" "dovecot" "openssl" "python3"))
(mail-test/server:require-sessions!)

(define robin mail-test/adding:robin)

(define (letter id) (mail-test/adding:letter id robin))

(define (sync!)
  (mail/sync:run)
  (test-runner:wait-until (lambda () (not (mail/sync:running?))))
  (check-equal? #f (mail/sync:result-message (mail/sync:last-result))))

(define (remove-and-stop!)
  (mail/accounts:remove! (mail-test/adding:added robin) #t)
  (mail-test/adding:stop!))

(define (folders) (mail-test/maildir:folders robin))

(test "folders inside the inbox on the server each stand under the name their role has, and an archive folder is made beside them"
  (mail-test/adding:start! 'inside-inbox 'no-archive)
  (for-each (lambda (id) (mail-test/server:deliver! robin (letter id))) '("one@x" "two@x"))
  (mail-test/adding:add! robin mail-test/signing:password "Robin" "t" (mail-test/maildir:mail-root))
  (check-equal? '("Archive" "Drafts" "INBOX" "Junk" "Sent" "Trash") (folders))
  (check-equal? 1 (mail/store:archive '("one@x") "1 thread"))
  (check-equal? 1 (mail/store:delete '("two@x") "1 thread"))
  (sync!)
  (check-equal? '("Archive") (mail-test/server:folders-holding robin "one@x"))
  (check-equal? '("Trash") (mail-test/server:folders-holding robin "two@x"))
  (remove-and-stop!))

(test "of a server that keeps a copy under each label only the inbox, the drafts, trash and spam and all mail are fetched, and archiving leaves all mail"
  (mail-test/adding:start! 'labels 'no-archive)
  (mail-test/server:deliver! robin (letter "one@x"))
  (for-each (lambda (name) (mail-test/server:deliver-to! robin name (letter "one@x"))) '("Label" "[Mail]/All"))
  (mail-test/adding:add! robin mail-test/signing:password "Robin" "t" (mail-test/maildir:mail-root))
  (check-equal? '("Drafts" "INBOX" "Junk" "Trash" "[Mail]/All") (folders))
  (check-equal? '("INBOX" "[Mail]/All") (mail-test/adding:folders-of robin "one@x"))
  (check-equal? 1 (mail/store:archive '("one@x") "1 thread"))
  (sync!)
  (check-equal? '("Label" "[Mail].All") (mail-test/server:folders-holding robin "one@x"))
  (remove-and-stop!))
