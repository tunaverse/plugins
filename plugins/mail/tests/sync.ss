#!tuna
(import (tuna) (test) (test-runner) (tables) (hooks) (options) (processes) (buffers) (document)
        (mail store) (mail sync) (mail-test maildir) (mail-test server))

(mail-test/maildir:require-programs! '("notmuch" "mbsync" "dovecot" "openssl" "python3"))
(mail-test/server:require-sessions!)
(mail-test/maildir:sample!)
(mail-test/maildir:hear!)

(define last-before-any (mail/sync:last-result))

(mail-test/server:start! '(("alice" . "secret") ("bob" . "secret")))

(define (deliver! user id subject)
  (mail-test/server:deliver! user
    (mail-test/maildir:simple-message id "Sender <sender@example.net>" (string-append user "@example.org") subject
      "Sun, 01 Nov 2026 09:00:00 +0000")))

(define (local! id)
  (mail-test/maildir:add-message! "purelymail/INBOX"
    (mail-test/maildir:simple-message id "Local <local@example.net>" "jay@example.org" "Arrived" "Sun, 01 Nov 2026 09:00:00 +0000")))

(define (finished-after thunk)
  (let ([result #f] [waiting #f] [calls 0])
    (define (note r)
      (set! calls (fx+ calls 1))
      (if waiting (let ([w waiting]) (set! waiting #f) (w (lambda () r))) (set! result r)))
    (hooks:add! mail/sync:finished note)
    (thunk)
    (let ([r (or result (suspend (lambda (resume) (set! waiting resume))))])
      (test-runner:wait-for-batch)
      (hooks:remove! mail/sync:finished note)
      (check-equal? 1 calls)
      r)))

(define (sync!) (finished-after mail/sync:run))

(define (said-after thunk) (mail-test/maildir:forget-said!) (let ([r (thunk)]) (values r (mail-test/maildir:said))))

(define (hook-file! name script)
  (let ([path (mail-test/maildir:home "Mail" ".notmuch" "hooks" name)])
    (mail-test/maildir:write-file! path (string-append "#!/bin/sh\n" script))
    (mail-test/maildir:run! "chmod" "+x" path)))

(define (no-hook! name) (mail-test/maildir:run! "rm" "-f" (mail-test/maildir:home "Mail" ".notmuch" "hooks" name)))

(define (sync-text) (let ([b (buffers:find "*mail-sync*")]) (buffers:text-between (buffers:document b) 1 (fx- (document:length (buffers:document b)) 1))))

(define alice '("srv" "alice" "printf secret"))

(test "before any sync there is no result"
  (check-equal? #f last-before-any))

(define (mbsync? p) (equal? '("mbsync" "-V" "--all") (processes:command-line p)))

(define (wait-for-mbsync!) (test-runner:wait-until (lambda () (exists mbsync? (processes:all)))))

(define (unread-said n) (format "Mail synced: ~a unread in the inbox" n))

(test "a sync runs mbsync -V --all as a process a quit does not ask about, then indexes, and says how many are unread in the inbox"
  (mail-test/server:write-mbsyncrc! (list alice))
  (for-each (lambda (i) (deliver! "alice" (format "s~a@example.net" i) (format "Server ~a" i))) '(1 2 3))
  (tables:set! mail/store:accounts "srv" (mail/store:account [maildir "srv"] [addresses "alice@example.org"]))
  (let ([changes 0] [before (mail/store:count "tag:unread and folder:purelymail/INBOX or tag:unread and folder:personal-gmail/INBOX")])
    (let ([note-change (lambda () (set! changes (fx+ changes 1)))])
      (hooks:add! mail/store:changed note-change)
      (let-values ([(result said)
                    (said-after
                      (lambda ()
                        (finished-after
                          (lambda ()
                            (mail/sync:run)
                            (check (mail/sync:running?))
                            (wait-for-mbsync!)
                            (let ([p (find mbsync? (processes:all))])
                              (check (processes:process? p))
                              (check-equal? #f (processes:query-on-exit? p)))))))])
        (hooks:remove! mail/store:changed note-change)
        (unless (eq? 'ok (mail/sync:result-status result))
          (display (mail-test/server:log-text) (current-error-port)))
        (check-equal? (list "Syncing mail…" (unread-said (+ before 3))) said)
        (check-equal? 'ok (mail/sync:result-status result))
        (check-equal? 3 (mail/sync:result-added result))
        (check-equal? #f (mail/sync:result-message result))
        (check (integer? (mail/sync:result-ended result)))
        (check (eq? result (mail/sync:last-result)))
        (check-equal? #f (mail/sync:running?))
        (check-equal? 1 changes)
        (check-equal? '("srv/INBOX") (mail-test/maildir:message-folders "s1@example.net"))))
    (let-values ([(result said) (said-after sync!)])
      (check-equal? (list "Syncing mail…" (unread-said (+ before 3))) said))))

(test "a sync asked for while one runs starts nothing and says how to stop it"
  (let-values ([(result said)
                (said-after (lambda () (finished-after (lambda () (mail/sync:run) (mail/sync:run)))))])
    (check-equal? '("Syncing mail…" "Mail is syncing; C-u G stops it") (list-head said 2))
    (check-equal? 3 (length said))))

(test "a PassCmd that fails fails the sync with its own line"
  (mail-test/server:write-mbsyncrc! '(("srv" "alice" "sh -c 'echo no item found >&2; exit 1'")))
  (let-values ([(result said) (said-after sync!)])
    (check-equal? '("Syncing mail…" "Mail sync failed: no item found") said)
    (check-equal? 'failed (mail/sync:result-status result))
    (check-equal? "no item found" (mail/sync:result-message result))))

(test "a refused connection fails the sync with mbsync's line, passing over its notices"
  (mail-test/server:write-mbsyncrc! (list alice) (cons 'port 1) (cons 'tls-keyword "SSLType"))
  (let-values ([(result said) (said-after sync!)])
    (check (mail-test/maildir:contains? (cadr said) "Mail sync failed: Cannot connect to 127.0.0.1 (127.0.0.1:1): Connection refused")))
  (options:set! mail/sync:command '("false"))
  (let-values ([(result said) (said-after sync!)])
    (check-equal? "Mail sync failed: false exited with code 1" (cadr said)))
  (options:unset! mail/sync:command))

(define (channels-and-errors)
  (filter (lambda (l) (or (and (fx> (string-length l) 8) (string=? "Channel " (substring l 0 8)))
                          (mail-test/maildir:contains? l "[AUTHENTICATIONFAILED]")))
          (mail-test/maildir:split-lines (sync-text))))

(test "a channel refused does not stop the others, and is named above its error, whatever follows it"
  (mail-test/server:write-mbsyncrc! (list alice '("bad" "bob" "printf wrong") '("last" "alice" "printf secret")))
  (for-each (lambda (i) (deliver! "alice" (format "t~a@example.net" i) (format "Second ~a" i))) '(1 2 3))
  (let-values ([(result said) (said-after sync!)])
    (check-equal? 'failed (mail/sync:result-status result))
    (check-equal? 3 (mail/sync:result-added result))
    (check (mail-test/maildir:contains? (mail/sync:result-message result) "[AUTHENTICATIONFAILED]"))
    (check-equal? (string-append "Mail sync failed: " (mail/sync:result-message result)) (cadr said))
    (check-equal? (list "Channel srv" "Channel bad" (mail/sync:result-message result) "Channel last") (channels-and-errors))))

(test "the sync's buffer holds the command line, what the program wrote, how it ended and the index"
  (let ([text (sync-text)])
    (check (mail-test/maildir:contains? text "mbsync -V --all\n"))
    (check (mail-test/maildir:contains? text "mbsync exited with code 1\n"))
    (check (mail-test/maildir:contains? text "notmuch new: 3 new\n"))
    (check (buffers:read-only? (buffers:find "*mail-sync*")))))

(test "the sync's buffer keeps the newest million characters, from the start of a line"
  (options:set! mail/sync:command '("sh" "-c" "yes 'a line of forty characters, forty in all' | head -n 30000; echo the last line"))
  (sync!)
  (options:unset! mail/sync:command)
  (let* ([text (sync-text)] [lines (mail-test/maildir:split-lines text)])
    (check (fx<= (string-length text) 1000000))
    (check (fx> (string-length text) 990000))
    (check-equal? "a line of forty characters, forty in all" (car lines))
    (check (member "the last line" lines))))

(test "mail another program is syncing is told as that, not as a failure, and indexed"
  (mail-test/server:write-mbsyncrc! (list alice))
  (let* ([marker (mail-test/maildir:home "holding")]
         [holder (processes:start "python3"
                   (list "-c" (string-append "import fcntl,sys,time; f=open(sys.argv[1],'a'); fcntl.lockf(f,fcntl.LOCK_EX); "
                                "open(sys.argv[2],'w').close(); time.sleep(600)")
                     (mail-test/maildir:home "Mail" "srv" "INBOX" ".mbsyncstate.lock") marker)
                   (lambda (bytes end) (void)) (lambda (status) (void)) (processes:options [query-on-exit #f]))])
    (test-runner:wait-until (lambda () (file-exists? marker)))
    (local! "beside1@example.org")
    (let-values ([(result said) (said-after sync!)])
      (check-equal? '("Syncing mail…" "Another sync is running") said)
      (check-equal? 'locked (mail/sync:result-status result))
      (check-equal? #f (mail/sync:result-message result))
      (check-equal? 1 (mail/sync:result-added result)))
    (processes:stop! holder)))

(test "a sync stopped while it runs still indexes and says it stopped"
  (mail-test/server:write-mbsyncrc! '(("srv" "alice" "sleep 600")))
  (local! "stop1@example.org")
  (let-values ([(result said) (said-after (lambda () (finished-after (lambda () (mail/sync:run) (wait-for-mbsync!) (mail/sync:stop)))))])
    (check-equal? '("Syncing mail…" "Mail sync stopped") said)
    (check-equal? 'stopped (mail/sync:result-status result))
    (check-equal? 1 (mail/sync:result-added result))))

(test "a sync stopped before its program has started never starts it"
  (options:set! mail/sync:command (list "touch" (mail-test/maildir:home "synced")))
  (let-values ([(result said) (said-after (lambda () (finished-after (lambda () (mail/sync:run) (mail/sync:stop)))))])
    (check-equal? '("Syncing mail…" "Mail sync stopped") said)
    (check-equal? 'stopped (mail/sync:result-status result))
    (check-equal? #f (file-exists? (mail-test/maildir:home "synced"))))
  (options:unset! mail/sync:command))

(test "stop with no sync running says so"
  (let-values ([(result said) (said-after mail/sync:stop)])
    (check-equal? '("Mail is not syncing") said)))

(define (ends-with? s end)
  (and (fx>= (string-length s) (string-length end)) (string=? end (substring s (fx- (string-length s) (string-length end)) (string-length s)))))

;; isync 1.5 writes its password prompt to standard error with no line
;; break, so the line also holds the prompt.
(test "stop while the sync indexes says the index ends by itself"
  (options:set! mail/sync:command #f)
  (let ([gate (mail-test/maildir:home "index-gate")])
    (hook-file! "pre-new" (format "while [ ! -e ~a ]; do sleep 0.01; done\n" gate))
    (let-values ([(result said)
                  (said-after
                    (lambda ()
                      (finished-after
                        (lambda ()
                          (mail/sync:run)
                          (mail/sync:stop)
                          (mail-test/maildir:write-file! gate "")))))])
      (check-equal? '("Syncing mail…" "Mail is indexing; it ends by itself") (list-head said 2))))
  (no-hook! "pre-new")
  (options:unset! mail/sync:command))

(test "an account with no PassCmd fails the sync, since no terminal can be asked"
  (mail-test/server:write-mbsyncrc! '(("srv" "alice" #f)))
  (let-values ([(result said) (said-after sync!)])
    (check (mail-test/maildir:contains? (cadr said) "Mail sync failed: "))
    (check (ends-with? (cadr said) "Skipping account srv, no password"))))

(test "a sync program that is not installed fails the sync, and the index still runs"
  (options:set! mail/sync:command '("no-such-mbsync" "--all"))
  (local! "missing1@example.org")
  (let-values ([(result said) (said-after sync!)])
    (check-equal? "Mail sync failed: could not start no-such-mbsync" (cadr said)))
  (options:unset! mail/sync:command))

(test "with no sync command a sync only indexes, with notmuch's hooks"
  (options:set! mail/sync:command #f)
  (hook-file! "pre-new" (format "touch ~a\n" (mail-test/maildir:home "pre-new-ran")))
  (local! "hooked1@example.org")
  (let-values ([(result said) (said-after sync!)])
    (check-equal? 1 (mail/sync:result-added result))
    (check (mail-test/maildir:contains? (cadr said) "Mail synced: "))
    (check (file-exists? (mail-test/maildir:home "pre-new-ran"))))
  (no-hook! "pre-new")
  (options:unset! mail/sync:command))

(test "a sync that succeeds fails when its index fails, with the index's line"
  (mail-test/server:write-mbsyncrc! (list alice))
  (hook-file! "pre-new" "echo 'no item found' >&2\nexit 1\n")
  (let-values ([(result said) (said-after sync!)])
    (check-equal? "Mail sync failed: no item found" (cadr said))
    (check-equal? 'failed (mail/sync:result-status result))
    (check-equal? 0 (mail/sync:result-added result)))
  (no-hook! "pre-new")
  (options:set! mail/store:notmuch-program "no-such-notmuch")
  (let-values ([(result said) (said-after sync!)])
    (check-equal? "Mail sync failed: could not start no-such-notmuch" (cadr said)))
  (options:unset! mail/store:notmuch-program))

(test "with no sync command and a pre-new hook that runs mbsync, the hook's first line is the failure"
  (options:set! mail/sync:command #f)
  (mail-test/server:write-mbsyncrc! '(("srv" "alice" "sh -c 'echo no item found >&2; exit 1'")))
  (hook-file! "pre-new" "exec mbsync --all\n")
  (let-values ([(result said) (said-after sync!)])
    (check-equal? "Mail sync failed: no item found" (cadr said)))
  (no-hook! "pre-new")
  (options:unset! mail/sync:command))

(test "when the sync and its index both fail, the sync's line is said"
  (mail-test/server:write-mbsyncrc! '(("srv" "alice" "sh -c 'echo no item found >&2; exit 1'")))
  (hook-file! "pre-new" "echo 'index refused' >&2\nexit 1\n")
  (let-values ([(result said) (said-after sync!)])
    (check-equal? "Mail sync failed: no item found" (cadr said))
    (check-equal? "no item found" (mail/sync:result-message result)))
  (no-hook! "pre-new"))

(test "a sync made outside Tuna is seen at the next search, with no index by Tuna"
  (mail-test/server:write-mbsyncrc! (list alice))
  (deliver! "alice" "outside1@example.net" "From the timer")
  (mail-test/maildir:run! "mbsync" "--all")
  (mail-test/maildir:notmuch "new")
  (check-equal? '("From the timer")
    (map mail/store:thread-subject (mail/store:search "id:outside1@example.net" 100 #f))))

(mail-test/server:stop!)
