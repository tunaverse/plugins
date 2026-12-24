#!tuna
(import (tuna) (test) (test-runner) (processes) (timers) (mail servers) (mail sign-in) (mail-test maildir) (mail-test server) (mail-test sending) (mail-test signing))

(mail-test/maildir:require-programs! '("curl" "dovecot" "openssl" "python3"))
(mail-test/server:require-sessions!)

(define robin "robin@work.example")
(define password mail-test/signing:password)

(mail-test/server:start! (list (cons robin password)))
(define smtp (mail-test/sending:start-tls! "ok" "authok"))
(mail-test/signing:trust! (mail-test/server:certificate) (mail-test/sending:certificate))

(define imap (mail-test/signing:receiving (mail-test/server:port)))

(define (letter id) (mail-test/maildir:simple-message id "A <a@b.example>" robin id "Sun, 01 Nov 2026 09:00:00 +0000"))

(define (told refusal) (and refusal (list (mail/sign-in:refusal-reason refusal) (mail/sign-in:refusal-text refusal))))

(define (try receiving sending . typed)
  (let-values ([(in out mailbox) (mail/sign-in:try receiving sending robin (if (pair? typed) (car typed) password))])
    (list (told in) (told out) mailbox)))

(define (sending-refusal mode . starttls)
  (let* ([server ((if (pair? starttls) mail-test/sending:start-starttls! mail-test/sending:start-tls!) mode mode)]
         [found (cadr (try imap (apply mail-test/signing:sending server starttls)))])
    (mail-test/sending:stop! server)
    found))

(define (receiving-refusal mode)
  (let* ([server (mail-test/signing:start-imap! mode)]
         [found (car (try (mail-test/signing:receiving (mail-test/signing:port server)) (mail-test/signing:sending smtp)))])
    (mail-test/signing:stop-imap! server)
    (values found (mail-test/signing:commands server))))

(test "both servers taking the password tells the folders of each role and how much mail there is"
  (for-each (lambda (id) (mail-test/server:deliver! robin (letter id))) '("one@x" "two@x"))
  (mail-test/server:deliver-to! robin "Sent" (letter "three@x"))
  (let* ([found (try imap (mail-test/signing:sending smtp))] [mailbox (caddr found)])
    (check-equal? '(#f #f) (list (car found) (cadr found)))
    (check-equal? '((sent . "Sent") (drafts . "Drafts") (trash . "Trash") (spam . "Junk") (archive . "Archive")) (mail/sign-in:mailbox-roles mailbox))
    (check-equal? #f (mail/sign-in:mailbox-all-mail mailbox))
    (check-equal? 3 (mail/sign-in:mailbox-messages mailbox))
    (check (> (mail/sign-in:mailbox-bytes mailbox) 100)))
  (check-equal? (list (format "AUTH ~a ~a" robin password)) (mail-test/sending:envelope smtp 0)))

(test "a server asked for TLS once connected is signed in to under it"
  (check-equal? #f (sending-refusal "authok" 'starttls)))

(test "a refused password says which server refused it and in what words, for each alone"
  (let ([found (try imap (mail-test/signing:sending smtp) "wrong")])
    (check-equal? '((password "imap.localhost refused the password: Authentication failed.") #f #f) found))
  (check-equal? '(password "smtp.localhost refused the password: 5.7.8 authentication credentials invalid") (sending-refusal "auth535"))
  (check-equal? '(password "smtp.localhost refused the password: 5.7.8 Not accepted. Learn more at 5.7.8 https://help.example") (sending-refusal "authlong"))
  (let-values ([(found commands) (receiving-refusal "silent")])
    (check-equal? '(password "imap.localhost refused the password") found)))

(test "a wrong password is tried once at each server"
  (let-values ([(found commands) (receiving-refusal "silent")])
    (check-equal? '("CAPABILITY" "AUTHENTICATE") commands)))

(test "a server's words are cleaned and cut, and dropped when they hold the password"
  (let-values ([(found commands) (receiving-refusal "odd")])
    (check (mail-test/maildir:starts-with? (cadr found) "imap.localhost refused the password: no knaht you xxx"))
    (check (fx< (string-length (cadr found)) 600)))
  (for-each
    (lambda (mode)
      (let-values ([(found commands) (receiving-refusal mode)])
        (check-equal? '(password "imap.localhost refused the password") found)))
    '("echo" "echo64"))
  (check-equal? '(password "smtp.localhost refused the password") (sending-refusal "authecho")))

(test "a server that offers no sign-in, or one in a browser alone, takes no password and is sent none"
  (check-equal? '(no-password "smtp.localhost takes no password at all") (sending-refusal "none"))
  (check-equal? '(no-password "smtp.localhost takes no password at all") (sending-refusal "authbrowser"))
  (for-each
    (lambda (mode)
      (let-values ([(found commands) (receiving-refusal mode)])
        (check-equal? '(no-password "imap.localhost takes no password at all") found)
        (check-equal? '("CAPABILITY") commands)))
    '("disabled" "browser")))

(test "a server that cannot be reached, or is not there, is told apart from one that refuses"
  (check-equal? '((network "imap.localhost does not answer") (not-found "nobody.invalid cannot be found") #f)
    (try (mail-test/signing:receiving 1) (make-server "nobody.invalid" 465 'tls 'whole))))

(test "a certificate this computer does not trust ends the try before the password is sent"
  (putenv "SSL_CERT_FILE" "")
  (let* ([sessions (mail-test/sending:sessions smtp)] [found (try imap (mail-test/signing:sending smtp))])
    (check-equal? 'certificate (car (car found)))
    (check (mail-test/maildir:starts-with? (cadr (car found)) "imap.localhost shows a certificate this computer does not trust: "))
    (check-equal? 'certificate (car (cadr found)))
    (check-equal? '() (mail-test/sending:envelope smtp sessions)))
  (mail-test/signing:trust! (mail-test/server:certificate) (mail-test/sending:certificate)))

;; Every program this process starts is looked at while it runs.
(define (while-watched thunk)
  (let ([seen '()] [done? #f])
    (define (read-all path) (guard (c [(i/o-error? c) ""]) (utf8->string (mail-test/maildir:read-file path))))
    (define watcher
      (spawn-task
        (lambda (restore)
          (let loop ()
            (unless done?
              (for-each
                (lambda (p)
                  (let ([pid (processes:pid p)])
                    (set! seen (cons* (format "~s" (processes:command-line p)) (read-all (format "/proc/~a/cmdline" pid)) (read-all (format "/proc/~a/environ" pid)) seen))))
                (processes:all))
              (suspend (lambda (resume) (spawn-task (lambda (restore) (resume void)))))
              (loop))))))
    (thunk)
    (set! done? #t)
    seen))

(define (holds-password? text) (exists (lambda (secret) (mail-test/maildir:contains? text secret)) (list password "cGEgc3N" "pa ss")))

(test "the password is in no argument and no environment, and the user's own curl settings are not read"
  (mail-test/maildir:write-file! (mail-test/maildir:home ".curlrc") (format "trace-ascii = ~s\n" (mail-test/maildir:home "trace")))
  (let ([seen (while-watched (lambda () (try imap (mail-test/signing:sending smtp))))])
    (check (exists (lambda (text) (mail-test/maildir:contains? text "curl")) seen))
    (check-equal? '() (filter holds-password? seen)))
  (check-equal? #f (file-exists? (mail-test/maildir:home "trace"))))

(test "a password of more than one line is refused before anything is asked"
  (check-equal? "A password is one line"
    (guard (c [(error? c) (condition-message c)]) (try imap (mail-test/signing:sending smtp) "one\nurl = \"https://x.example\""))))

(define (try-with-time-over mode commands)
  (let* ([server (mail-test/signing:start-imap! mode)] [found #f])
    (timers:hold-clock!)
    (spawn-task (lambda (restore) (set! found (try (mail-test/signing:receiving (mail-test/signing:port server)) (mail-test/signing:sending smtp)))))
    (test-runner:wait-until (lambda () (fx= commands (length (mail-test/signing:commands server)))) (lambda () (mail-test/signing:commands server)))
    (timers:advance! 29)
    (test-runner:wait-for-batch)
    (check-equal? #f found)
    (timers:advance! 1)
    (test-runner:wait-until (lambda () found))
    (timers:release-clock!)
    (mail-test/signing:stop-imap! server)
    (check-equal? '() (filter (lambda (p) (string=? "curl" (car (processes:command-line p)))) (processes:all)))
    found))

(test "the whole try ends after 30 seconds, and a server that took the password and did not count its mail is taken without"
  (let* ([found (try-with-time-over "quiet" 8)] [mailbox (caddr found)])
    (check-equal? '(#f #f) (list (car found) (cadr found)))
    (check-equal? '(sent drafts trash spam archive) (map car (mail/sign-in:mailbox-roles mailbox)))
    (check-equal? '(#f #f) (list (mail/sign-in:mailbox-messages mailbox) (mail/sign-in:mailbox-bytes mailbox))))
  (check-equal? '((network "imap.localhost does not answer") #f #f) (try-with-time-over "nameless" 8)))

(test "a server that sends without end is given up"
  (let-values ([(found commands) (receiving-refusal "flood")])
    (check-equal? '(network "imap.localhost sends more than Tuna reads") found)))

(test "words that hold the password are told when it is parted by what is not shown, or by spaces"
  (let ([secrets (mail/sign-in:secrets "s3cret  word" '("robin"))])
    (check-equal? '(#t #t #t #f)
      (map (lambda (text) (and (mail/sign-in:holds-secret? text secrets) #t))
           '("x s3cret  wordy" "s3c\x200b;ret word" "AHJvYmluAHMzY3JldCAgd29yZA==" "s3cret")))))

(test "a quit ends the tries"
  (let* ([gate (mail-test/sending:start-tls! "slow" "silentgreeting")]
         [t (spawn-task (lambda (restore) (guard (c [(cancelled? c) 'quit]) (try imap (mail-test/signing:sending gate)))))])
    (test-runner:wait-until (lambda () (fx= 1 (mail-test/sending:sessions gate))))
    (cancel-task t)
    (let-values ([(how detail) (join-task t)]) (check-equal? '(quit) detail))
    (test-runner:wait-until (lambda () (not (exists (lambda (p) (string=? "curl" (car (processes:command-line p)))) (processes:all)))))
    (mail-test/sending:stop! gate)))

(mail-test/server:stop!)

(define (mailbox-of . options)
  (apply mail-test/server:start! (list (cons robin password)) options)
  (mail-test/signing:trust! (mail-test/server:certificate) (mail-test/sending:certificate))
  (for-each (lambda (id) (mail-test/server:deliver! robin (letter id))) '("one@x" "two@x"))
  (let ([mailbox (caddr (try (mail-test/signing:receiving (mail-test/server:port)) (mail-test/signing:sending smtp)))])
    mailbox))

(test "folders inside the inbox on the server are named as mbsync names them here"
  (let ([mailbox (mailbox-of 'inside-inbox 'no-archive)])
    (check-equal? '((sent . "Sent") (drafts . "Drafts") (trash . "Trash") (spam . "Junk")) (mail/sign-in:mailbox-roles mailbox))
    (check-equal? 2 (mail/sign-in:mailbox-messages mailbox)))
  (mail-test/server:stop!))

(test "a server that keeps a copy under each label tells its folder of all mail, and only what is fetched is counted"
  (let ([mailbox (mailbox-of 'labels 'no-archive)])
    (check-equal? "[Mail]/All" (mail/sign-in:mailbox-all-mail mailbox))
    (check-equal? '((sent . server) (archive . remove) (drafts . "Drafts") (trash . "Trash") (spam . "Junk")) (mail/sign-in:mailbox-roles mailbox))
    (for-each (lambda (name id) (mail-test/server:deliver-to! robin name (letter id))) '("Label" "[Mail]/All" "[Mail]/All") '("one@x" "one@x" "two@x"))
    (check-equal? 4 (mail/sign-in:mailbox-messages (caddr (try (mail-test/signing:receiving (mail-test/server:port)) (mail-test/signing:sending smtp))))))
  (mail-test/server:stop!))

(mail-test/sending:stop! smtp)
