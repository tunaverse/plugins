#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (options) (buffers) (echo-area) (timers)
        (mail) (mail store) (mail sync) (mail list) (mail-test maildir) (mail-test screens))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(mail-test/maildir:stub-msmtp! "--file=/none")

(define (stub! script)
  (let ([path (mail-test/maildir:home "bin" "fetch")])
    (mail-test/maildir:write-file! path (string-append "#!/bin/sh\n" script))
    (mail-test/maildir:run! "chmod" "+x" path)
    (options:set! mail/sync:command (list path))))

(define (ended?) (not (mail/sync:running?)))

(define (said? message) (lambda () (equal? message (echo-area:current-message))))

(mail:mail)

(test "G fetches mail, says so while it does and when it has, and the list shows what came"
  (let ([path (mail-test/maildir:home "arriving")])
    (mail-test/maildir:write-file! path
      (mail-test/screens:letter "sync1" "Ann" "Fetched" (time-second (current-time))))
    (stub! (format "while [ ! -e ~a.go ]; do sleep 0.05; done\ncp ~a ~a/purelymail/INBOX/new/1796500000.1.fetched\n" path path (mail-test/maildir:mail-root)))
    (test-user:press! "G")
    (check-equal? "Syncing mail…" (echo-area:current-message))
    (test-user:press! "G")
    (check-equal? "Mail is syncing; C-u G stops it" (echo-area:current-message))
    (mail-test/maildir:write-file! (string-append path ".go") "")
    (mail-test/screens:wait-until (said? "Mail synced: 5 unread in the inbox"))
    (mail-test/screens:wait-until (lambda () (string=? "Ann Fetched" (car (mail-test/screens:lines)))))
    (check-equal? "Frank Re: Re: plans" (mail-test/screens:line-at-point))))

(test "g during a fetch lists what has arrived so far"
  (stub! "exec sleep 1000\n")
  (test-user:press! "G")
  (mail-test/maildir:add-message! "purelymail/INBOX"
    (mail-test/screens:letter "sofar1" "Cy" "So far" (+ 30 (time-second (current-time)))))
  (mail-test/screens:press-until! "g" (lambda () (string=? "Cy So far" (car (mail-test/screens:lines)))))
  (check (mail/sync:running?))
  (test-user:press! "C-u G")
  (mail-test/screens:wait-until ended?))

(test "C-u G stops a fetch, and says so"
  (stub! "exec sleep 1000\n")
  (test-user:press! "G C-u G")
  (mail-test/screens:wait-until (said? "Mail sync stopped"))
  (check (ended?)))

(test "G while another program fetches says so"
  (let ([path (mail-test/maildir:home "bin" "mbsync")])
    (mail-test/maildir:write-file! path "#!/bin/sh\necho 'Channel work'; echo 'Error: channel :far:a-:near:a is locked' >&2; exit 1\n")
    (mail-test/maildir:run! "chmod" "+x" path)
    (options:set! mail/sync:command (list path "-V" "--all"))
    (test-user:press! "G")
    (mail-test/screens:wait-until (said? "Another sync is running"))))

(test "a fetch the timer starts brings its mail into the list, and says so only when more is unread"
  (timers:hold-clock!)
  (stub! (format "cp ~a ~a/purelymail/INBOX/new/1796500000.2.fetched\n" (mail-test/maildir:home "arriving2") (mail-test/maildir:mail-root)))
  (mail-test/maildir:write-file! (mail-test/maildir:home "arriving2")
    (mail-test/screens:letter "sync2" "Bob" "By itself" (+ 60 (time-second (current-time)))))
  (echo-area:message! "")
  (options:set! mail/sync:interval 600)
  (mail-test/screens:wait-until (said? "Mail synced: 7 unread in the inbox"))
  (mail-test/screens:wait-until (lambda () (string=? "Bob By itself" (car (mail-test/screens:lines)))))
  (stub! "exit 0\n")
  (echo-area:message! "")
  (let ([before (mail/sync:last-result)])
    (timers:advance! 600)
    (mail-test/screens:wait-until (lambda () (and (ended?) (not (eq? before (mail/sync:last-result)))))))
  (check-equal? #f (echo-area:current-message))
  (options:set! mail/sync:interval #f)
  (timers:release-clock!))
