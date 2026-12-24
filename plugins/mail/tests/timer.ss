#!tuna
(import (tuna) (test) (test-runner) (tables) (hooks) (options) (processes) (timers) (mail store) (mail sync) (mail-test maildir) (mail-test server))

(mail-test/maildir:require-programs! '("notmuch" "mbsync" "dovecot" "openssl"))
(mail-test/server:require-sessions!)
(mail-test/maildir:sample!)
(mail-test/maildir:hear!)
(mail-test/server:start! '(("alice" . "secret")))
(mail-test/server:write-mbsyncrc! '(("srv" "alice" "printf secret")))

(define ends 0)
(define waiting #f)
(hooks:add! mail/sync:finished
  (lambda (r) (set! ends (fx+ ends 1)) (when waiting (let ([w waiting]) (set! waiting #f) (w void)))))

(define (until-ends! n)
  (unless (fx>= ends n) (suspend (lambda (resume) (set! waiting resume))) (until-ends! n)))

(tables:set! mail/store:accounts "srv" (mail/store:account [maildir "srv"] [addresses "alice@example.org"]))

(define (tick!)
  (let ([n ends])
    (timers:advance! 600)
    (until-ends! (fx+ n 1))))

(define (deliver! id)
  (mail-test/server:deliver! "alice"
    (mail-test/maildir:simple-message id "Sender <s@example.net>" "alice@example.org" "Tick" "Sun, 01 Nov 2026 09:00:00 +0000")))

(define (syncs-running)
  (length (filter (lambda (p) (equal? '("mbsync" "-V" "--all") (processes:command-line p))) (processes:all))))

(timers:hold-clock!)

(test "an interval starts a sync at once and one each interval after; the timer's syncs say only that the inbox has more unread mail"
  (options:set! mail/sync:interval 600)
  (timers:advance! 0)
  (check (mail/sync:running?))
  (until-ends! 1)
  (check-equal? '() (mail-test/maildir:said))
  (deliver! "tick1@example.net")
  (timers:advance! 599)
  (check-equal? #f (mail/sync:running?))
  (timers:advance! 1)
  (check (mail/sync:running?))
  (until-ends! 2)
  (check-equal? (list (format "Mail synced: ~a unread in the inbox" (mail/store:count "tag:unread and folder:/INBOX$/")))
    (mail-test/maildir:said)))

(test "a tick while a sync runs starts nothing and says nothing"
  (mail-test/maildir:forget-said!)
  (mail-test/server:write-mbsyncrc! '(("srv" "alice" "sleep 600")))
  (timers:advance! 600)
  (test-runner:wait-until (lambda () (fx= 1 (syncs-running))))
  (timers:advance! 600)
  (check-equal? 1 (syncs-running))
  (check-equal? '() (mail-test/maildir:said)))

(test "a run says how long it has taken when a sync is asked for, and once by itself after an hour"
  (mail/sync:run)
  (check-equal? "Mail has been syncing for 10 minutes; C-u G stops it" (mail-test/maildir:last-said))
  (mail-test/maildir:forget-said!)
  (timers:advance! 2940)
  (check-equal? '() (mail-test/maildir:said))
  (timers:advance! 60)
  (check-equal? '("Mail has been syncing for 60 minutes; C-u G stops it") (mail-test/maildir:said))
  (timers:advance! 7200)
  (check-equal? 1 (length (mail-test/maildir:said)))
  (mail-test/maildir:forget-said!)
  (let ([n ends])
    (mail/sync:stop)
    (until-ends! (fx+ n 1)))
  (check-equal? '("Mail sync stopped") (mail-test/maildir:said)))

(test "a timer's failure is said once, again when its text changes, and again after a sync that went well"
  (let ([fail (lambda (reason) (options:set! mail/sync:command (list "sh" "-c" (format "echo ~a >&2; exit 1" reason))))])
    (mail-test/maildir:forget-said!)
    (fail "one")
    (tick!)
    (tick!)
    (fail "two")
    (tick!)
    (check-equal? '("Mail sync failed: one" "Mail sync failed: two") (mail-test/maildir:said))
    (options:set! mail/sync:command '("true"))
    (tick!)
    (fail "two")
    (tick!)
    (check-equal? '("Mail sync failed: one" "Mail sync failed: two" "Mail sync failed: two") (mail-test/maildir:said))))

(test "mail that arrives while a failure already said goes on is told"
  (mail-test/maildir:forget-said!)
  (mail-test/maildir:add-message! "purelymail/INBOX"
    (mail-test/maildir:simple-message "beside@example.net" "Sender <s@example.net>" "alice@example.org" "Beside" "Sun, 01 Nov 2026 09:00:00 +0000"))
  (tick!)
  (check-equal? 1 (length (mail-test/maildir:said)))
  (check (mail-test/maildir:contains? (mail-test/maildir:last-said) " unread in the inbox")))

(define inbox-unread "tag:unread and folder:/INBOX$/")

(define (arrive! id)
  (mail-test/maildir:add-message! "purelymail/INBOX"
    (mail-test/maildir:simple-message id "Sender <s@example.net>" "jay@example.org" "Meanwhile" "Sun, 01 Nov 2026 09:00:00 +0000")))

;; Runs meanwhile while a timer's sync has its program running.
(define (tick-with! meanwhile)
  (let ([n ends] [started (mail-test/maildir:home "fetching")] [gate (mail-test/maildir:home "fetched")])
    (mail-test/maildir:run! "rm" "-f" started gate)
    (options:set! mail/sync:command
      (list "sh" "-c" (format "touch ~a; while [ ! -e ~a ]; do sleep 0.01; done" started gate)))
    (timers:advance! 600)
    (test-runner:wait-until (lambda () (file-exists? started)))
    (meanwhile)
    (mail-test/maildir:write-file! gate "")
    (until-ends! (fx+ n 1))))

(test "mail another index picked up while a timer's sync ran is told"
  (mail-test/maildir:forget-said!)
  (tick-with! (lambda () (arrive! "meanwhile1@example.net") (mail/store:index!)))
  (check-equal? (list (format "Mail synced: ~a unread in the inbox" (mail/store:count inbox-unread))) (mail-test/maildir:said)))

(test "mail that arrives while the user reads other mail is told, though fewer messages are unread than at the start"
  (mail-test/maildir:forget-said!)
  (let ([unread (mail/store:count inbox-unread)])
    (tick-with!
      (lambda ()
        (mail/store:tag! '("meanwhile1@example.net" "beside@example.net") '("-unread"))
        (arrive! "meanwhile2@example.net")))
    (check-equal? (list (format "Mail synced: ~a unread in the inbox" (- unread 1))) (mail-test/maildir:said))))

(test "a timer's sync that brings nothing says nothing"
  (mail-test/maildir:forget-said!)
  (tick-with! void)
  (check-equal? '() (mail-test/maildir:said)))

(test "a timer's sync says nothing while another program syncs"
  (mail-test/maildir:forget-said!)
  (options:set! mail/sync:command '("sh" "-c" "echo 'Error: channel :srv-remote:INBOX-:srv-local:INBOX is locked' >&2; exit 1"))
  (tick!)
  (check-equal? 'locked (mail/sync:result-status (mail/sync:last-result)))
  (check-equal? '() (mail-test/maildir:said))
  (options:unset! mail/sync:command))

(test "an interval set to #f stops the timer, and a sync going on finishes"
  (mail-test/server:write-mbsyncrc! '(("srv" "alice" "printf secret")))
  (timers:advance! 600)
  (check (mail/sync:running?))
  (options:set! mail/sync:interval #f)
  (test-runner:wait-until (lambda () (not (mail/sync:running?))))
  (check-equal? 'ok (mail/sync:result-status (mail/sync:last-result)))
  (timers:advance! 1200)
  (check-equal? #f (mail/sync:running?)))

(timers:release-clock!)
(mail-test/server:stop!)
