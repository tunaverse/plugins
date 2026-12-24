#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (tables) (options) (buffers) (views) (echo-area) (timers) (processes) (plugins)
        (mail) (mail store) (mail servers) (mail sign-in) (mail accounts) (mail setup) (mail sync) (mail list) (mail drives) (mail-test maildir) (mail-test screens) (mail-test adding))

(mail-test/maildir:require-programs! '("notmuch"))

(define robin "robin@work.example")
(define dee "dee@home.example")
(define gate (mail-test/maildir:home "gate"))
(define ran (mail-test/maildir:home "ran"))
(define refusal (mail-test/maildir:home "refusal"))

;; A fetch of the folders waits at the gate, the inbox's brings two
;; messages the first time. With a refusal, dee's password is refused so.
(let ([path (mail-test/maildir:home "bin" "mbsync")])
  (mail-test/maildir:write-file! path
    (format "#!/bin/sh
[ \"$1\" = --version ] && { echo 'isync 1.5.1'; exit 0; }
for channel in \"$@\"; do :; done
echo \"$channel\" >> ~a
address=${channel#*-}
[ $address = dee@home.example ] && [ -e ~a ] && { cat ~a >&2; exit 1; }
inbox=~a/$address/INBOX
case $channel in
inbox-*) [ -d $inbox ] || { mkdir -p $inbox/cur $inbox/new $inbox/tmp; cp ~a/one ~a/two $inbox/new/; };;
*) while [ ! -e ~a ]; do sleep 0.05; done;;
esac
" ran refusal refusal (mail-test/maildir:mail-root) (mail-test/maildir:home "letters") (mail-test/maildir:home "letters") gate))
  (mail-test/maildir:run! "chmod" "+x" path)
  (putenv "PATH" (string-append (mail-test/maildir:home "bin") ":" (getenv "PATH"))))

(define (letter! name path) (mail-test/maildir:write-file! path (mail-test/adding:letter name robin)))

(for-each (lambda (name) (letter! name (mail-test/maildir:home "letters" name))) '("one" "two"))

(define (account address expected)
  (mail/accounts:make address "Robin" (make-server "imap.home.example" 993 'tls 'whole) (make-server "smtp.home.example" 465 'tls 'whole) #f
    (mail/sign-in:make-mailbox '((archive . "Archive")) #f expected #f)))

(define (runs) (if (file-exists? ran) (mail-test/maildir:split-lines (mail-test/adding:text-of ran)) '()))

(define (wait-for-run! channel) (test-runner:wait-until (lambda () (member channel (runs))) runs))

(define (archive! name) (letter! name (string-append (mail-test/maildir:mail-root) "/" robin "/Archive/new/" name)))

(define (bar) (map (lambda (e) (list (test-user:element-attribute e "value") (test-user:element-attribute e "max"))) (mail-test/screens:elements "mail-account-progress")))

(timers:hold-clock!)

(test "the inbox is indexed and can be read while the rest arrives, which is counted in the account's folder"
  (mail:accounts)
  (mail/accounts:add! (account robin 20) "secret" (mail-test/maildir:mail-root))
  (wait-for-run! (string-append "folders-" robin))
  (check-equal? "The inbox is here" (echo-area:current-message))
  (check-equal? 2 (mail/store:count "*"))
  (timers:advance! 0)
  (mail-test/adding:wait-until-shows! "The inbox is here, 2 messages. Fetching the rest: 2 of 20")
  (check-equal? '(("2" "20")) (bar))
  (for-each archive! '("three" "four" "five"))
  (timers:advance! 2)
  (mail-test/adding:wait-until-shows! "Fetching the rest: 5 of 20")
  (check-equal? 'rest (mail/sync:account-stage (mail-test/adding:added robin))))

(test "M-x mail lists what is here during the first fetch"
  (mail:mail)
  (check-equal? "*mail: inbox*" (mail-test/screens:shown-name))
  (check (member "Ann one" (mail-test/screens:lines)))
  (mail-test/screens:press-until-shown! "q" "*mail accounts*"))

(test "an account added during a fetch stops it, and it starts again with both, the inboxes first"
  (delete-file ran)
  (mail/accounts:add! (account dee 3) "secret" (mail-test/maildir:mail-root))
  (wait-for-run! (string-append "folders-" robin))
  (check-equal? (list (string-append "inbox-" robin) (string-append "inbox-" dee) (string-append "folders-" robin)) (runs)))

(test "a fetch stopped goes on at the next, and the count is given up once all has come"
  (mail/sync:stop)
  (test-runner:wait-until (lambda () (not (mail/sync:running?))))
  (check-equal? 20 (mail/accounts:expected (mail-test/adding:added robin)))
  (check-equal? #f (mail/sync:account-fetched (mail-test/adding:added robin)))
  (mail-test/maildir:write-file! gate "")
  (mail/sync:run)
  (test-runner:wait-until (lambda () (not (mail/sync:running?))))
  (check-equal? '(#f #f) (map mail/accounts:expected (mail/accounts:all)))
  (mail-test/adding:wait-until-shows! "Fetched at ")
  (check-equal? '() (bar)))

(define (wait-until-fetched!) (test-runner:wait-until (lambda () (not (mail/sync:running?)))))

(define (runs-after seconds)
  (when (file-exists? ran) (delete-file ran))
  (timers:advance! seconds)
  (test-runner:wait-until (lambda () (not (mail/sync:running?))))
  (length (runs)))

(test "with an account mail is fetched at the start and every 5 minutes, unless mail/sync:interval is #f"
  (plugins:configuration-loaded)
  (check-equal? '(4 0 4) (list (runs-after 0) (runs-after 299) (runs-after 1)))
  (options:set! mail/sync:interval #f)
  (check-equal? 0 (runs-after 900))
  ;; Which starts a fetch at once.
  (options:unset! mail/sync:interval)
  (timers:advance! 0)
  (wait-until-fetched!))

(define robins (list (string-append "inbox-" robin) (string-append "folders-" robin)))
(define dees-inbox (string-append "inbox-" dee))

(define (refuse! answer)
  (mail-test/maildir:write-file! refusal (string-append "IMAP command 'AUTHENTICATE PLAIN <authdata>' returned an error: " answer "\n")))

(define (runs-at-timer) (runs-after 300) (list-sort string<? (runs)))

(define not-again "It is not tried again until p or G.")

(test "a password refused is not tried again by the timer, and the other accounts go on; G tries it once, and p the new one"
  (mail:accounts)
  (refuse! "NO [AUTHENTICATIONFAILED] Authentication failed.")
  (check (member dees-inbox (runs-at-timer)))
  (mail-test/adding:wait-until-shows! not-again)
  (check-equal? (list-sort string<? robins) (runs-at-timer))
  (check-equal? (list-sort string<? robins) (runs-at-timer))
  (mail-test/adding:wait-until-shows! not-again)
  (mail/accounts:change! (mail-test/adding:added robin) #f)
  (wait-until-fetched!)
  (check-equal? #f (member dees-inbox (runs)))
  (delete-file ran)
  (test-user:press! "G")
  (wait-for-run! dees-inbox)
  (wait-until-fetched!)
  (check-equal? (list-sort string<? robins) (runs-at-timer))
  (delete-file refusal)
  (delete-file ran)
  (mail/accounts:change! (mail-test/adding:added dee) "new")
  (wait-for-run! (string-append "folders-" dee))
  (wait-until-fetched!)
  (check-equal? 4 (length (runs-at-timer)))
  (mail-test/screens:wait-until (lambda () (not (mail-test/adding:shows? not-again)))))

(test "a server's passing fault, though it answers the sign-in, is no refusal of the password and is tried again, as is a server that is not there"
  (for-each
    (lambda (said)
      (mail-test/maildir:write-file! refusal said)
      (check (member dees-inbox (runs-at-timer)))
      (check-equal? #f (mail/sync:failure-password? (mail/sync:account-failure (mail-test/adding:added dee))))
      (check (member dees-inbox (runs-at-timer))))
    '("IMAP command 'AUTHENTICATE PLAIN <authdata>' returned an error: NO [UNAVAILABLE] Temporary authentication failure.\n"
      "IMAP command 'LOGIN <user> <pass>' returned an error: NO [ALERT] Too many simultaneous connections. (Failure)\n"
      "Error: certificate has expired\n"
      "Cannot resolve server 'imap.home.example': Temporary failure in name resolution\n"))
  (check-equal? #f (mail-test/adding:shows? not-again))
  (delete-file refusal)
  (check-equal? 4 (length (runs-at-timer)))
  (delete-file ran))

(test "a drive that goes between two channels ends the fetch there"
  (delete-file gate)
  (delete-file ran)
  (mail/sync:run)
  (wait-for-run! (string-append "folders-" robin))
  (rename-file (mail-test/maildir:mail-root) (mail-test/maildir:home "away"))
  (mail-test/maildir:write-file! gate "")
  (test-runner:wait-until (lambda () (not (mail/sync:running?))))
  (check-equal? #f (member (string-append "folders-" dee) (runs)))
  (check-equal? "The mail folder ~/Mail is not there. Is its drive connected?" (mail/sync:result-message (mail/sync:last-result)))
  (rename-file (mail-test/maildir:home "away") (mail-test/maildir:mail-root)))

(test "one that runs out of room is stopped, and says so on its row"
  (delete-file gate)
  (delete-file ran)
  (let ([room (expt 10 12)])
    (override-set! mail/drives:room (lambda (path) room))
    (mail/sync:run)
    (wait-for-run! (string-append "folders-" robin))
    (set! room 1000)
    (timers:advance! 5)
    (test-runner:wait-until (lambda () (not (mail/sync:running?))))
    (check-equal? "less than 500 MB is free on the drive of ~/Mail, so no mail is fetched" (mail/sync:result-message (mail/sync:last-result)))
    (check-equal? #f (member (string-append "folders-" dee) (runs)))
    (mail-test/adding:wait-until-shows! "failed: less than 500 MB is free")
    (override-remove! mail/drives:room)
    (timers:release-clock!)))
