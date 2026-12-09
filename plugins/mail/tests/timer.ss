(import (tuna) (test) (test-runner) (hooks) (options) (processes) (timers) (mail store) (mail sync) (mail-test maildir) (mail-test server))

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

(define (syncs-running)
  (length (filter (lambda (p) (equal? '("mbsync" "--all") (processes:command-line p))) (processes:all))))

(timers:hold-clock!)

(test "an interval starts a sync at once and one each interval after; the timer's syncs say only new mail"
  (options:set! mail/sync:interval 600)
  (timers:advance! 0)
  (check (mail/sync:running?))
  (until-ends! 1)
  (check-equal? '() (mail-test/maildir:said))
  (mail-test/server:deliver! "alice"
    (mail-test/maildir:simple-message "tick1@example.net" "Sender <s@example.net>" "alice@example.org" "Tick" "Sun, 01 Nov 2026 09:00:00 +0000"))
  (timers:advance! 599)
  (check-equal? #f (mail/sync:running?))
  (timers:advance! 1)
  (check (mail/sync:running?))
  (until-ends! 2)
  (check-equal? '("Mail synced: 1 new") (mail-test/maildir:said)))

(test "a tick while a sync runs starts nothing and says nothing, and a timer's failure is said"
  (mail-test/maildir:forget-said!)
  (mail-test/server:write-mbsyncrc! '(("srv" "alice" "sleep 600")))
  (timers:advance! 600)
  (check-equal? 1 (syncs-running))
  (timers:advance! 600)
  (check-equal? 1 (syncs-running))
  (check-equal? '() (mail-test/maildir:said))
  (mail/sync:stop)
  (until-ends! 3)
  (check-equal? '("Mail sync stopped") (mail-test/maildir:said))
  (mail-test/maildir:forget-said!)
  (mail-test/server:write-mbsyncrc! '(("srv" "alice" "sh -c 'echo no item found >&2; exit 1'")))
  (timers:advance! 600)
  (until-ends! 4)
  (check-equal? '("Mail sync failed: no item found") (mail-test/maildir:said)))

(test "an interval set to #f stops the timer, and a sync going on finishes"
  (mail-test/server:write-mbsyncrc! '(("srv" "alice" "printf secret")))
  (timers:advance! 600)
  (check (mail/sync:running?))
  (options:set! mail/sync:interval #f)
  (until-ends! 5)
  (check-equal? 'ok (mail/sync:result-status (mail/sync:last-result)))
  (timers:advance! 1200)
  (check-equal? #f (mail/sync:running?))
  (check-equal? 5 ends))

(timers:release-clock!)
(mail-test/server:stop!)
