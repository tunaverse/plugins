#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (views) (options) (tables) (buffers) (document) (layout)
        (echo-area) (mail) (mail store) (mail sync) (mail list) (mail setup) (mail-test maildir) (mail-test screens))

(mail-test/maildir:require-programs! '("notmuch"))

(define (stub! name script)
  (let ([path (mail-test/maildir:home "bin" name)])
    (mail-test/maildir:write-file! path (string-append "#!/bin/sh\n" script))
    (mail-test/maildir:run! "chmod" "+x" path)
    path))

(define (stub-mbsync! script)
  (options:set! mail/sync:command
    (list (stub! "mbsync" (string-append "[ \"$1\" = --version ] && { echo 'isync 1.5.1'; exit 0; }\n" script)) "-V" "--all")))

(putenv "PATH" (string-append (mail-test/maildir:home "bin") ":" (getenv "PATH")))

(define (texts tone)
  (map test-user:element-text
       (filter (lambda (e) (equal? tone (test-user:element-attribute e "data-tone"))) (mail-test/screens:elements "mail-account-line"))))

(define (wrong) (texts "bad"))

(define (buttons) (map test-user:element-text (mail-test/screens:elements "ui-button")))

(define with-accounts "a adds an account. On an account: RET its inbox, p password, t two-way or read-only, c change, D remove. f mail folder, G fetch, q leave")

(stub-mbsync! "exit 0\n")
(stub! "curl" "exit 0\n")
(mail-test/maildir:stub-msmtp!)

(test "M-x mail with no account shows the screen that adds one"
  (mail:mail)
  (check-equal? "*mail accounts*" (mail-test/screens:shown-name))
  (test-user:settle)
  (check-equal?
    '("Mail accounts" "No account yet. Tuna needs an address and its password." "Add account…"
      "Any provider that takes a password over IMAP and SMTP works. One that lets you in only through its own page in a browser does not.")
    (mail-test/screens:lines))
  (check-equal? '(h1) (map car (mail-test/screens:elements "mail-accounts-title")))
  (check (buffers:read-only? (mail-test/screens:shown))))

(test "a program that is missing is named with its package, a says the same in place of asking, and g sees it once it is there"
  (options:set! mail/store:notmuch-program "no-such-notmuch")
  (options:set! mail/send:program '("no-such-msmtp"))
  (let ([notmuch "no-such-notmuch is not installed. It finds mail; your system's notmuch package has it"])
    (mail-test/screens:press-until! "g" (lambda () (fx= 2 (length (wrong)))))
    (check-equal? (list notmuch "no-such-msmtp is not installed. It sends mail; your system's msmtp package has it") (wrong))
    (check-equal? '() (buttons))
    (check-equal? "g checks again" (car (last-pair (mail-test/screens:lines))))
    (check-equal? notmuch (mail-test/screens:refused-by "a")))
  (options:unset! mail/store:notmuch-program)
  (mail-test/maildir:stub-msmtp!)
  (mail-test/screens:press-until! "g" (lambda () (null? (wrong))))
  (check-equal? '("Add account…") (buttons)))

(define (without! program thunk)
  (let ([path (getenv "PATH")] [folder (mail-test/maildir:home "few")])
    (mail-test/maildir:run! "rm" "-rf" folder)
    (mail-test/maildir:run! "mkdir" "-p" folder)
    (for-each
      (lambda (name)
        (unless (string=? name program)
          (mail-test/maildir:run! "sh" "-c" (format "ln -s \"$(command -v ~a)\" ~a/~a" name folder name))))
      '("notmuch" "mbsync" "curl" "df" "sh"))
    (putenv "PATH" folder)
    (thunk)
    (putenv "PATH" path)))

(test "mbsync and curl are asked for too"
  (for-each
    (lambda (program text)
      (without! program (lambda () (mail-test/screens:press-until! "g" (lambda () (equal? (list text) (wrong)))))))
    '("mbsync" "curl")
    '("mbsync is not installed. It fetches mail; your system's isync package has it"
      "curl is not installed. It tries a sign-in; your system's curl package has it"))
  (mail-test/screens:press-until! "g" (lambda () (null? (wrong)))))

(test "isync 1.5.0, which leaves out the inbox, is refused"
  (stub! "mbsync" "echo 'isync 1.5.0'\n")
  (mail-test/screens:press-until! "g" (lambda () (equal? '("isync 1.5.0 leaves out the inbox; install 1.5.1 or later") (wrong))))
  (check-equal? "isync 1.5.0 leaves out the inbox; install 1.5.1 or later" (mail-test/screens:refused-by "a"))
  (stub-mbsync! "exit 0\n")
  (mail-test/screens:press-until! "g" (lambda () (null? (wrong)))))

(test "an account of init.ss stands there with what its set-up lacks, and is changed there"
  (mail-test/maildir:use-accounts!)
  (mail-test/screens:press-until! "g" (lambda () (pair? (wrong))))
  (check-equal? '("~/.notmuch-config is missing" "~/.mbsyncrc is missing" "~/.msmtprc is missing") (wrong))
  (check-equal? '("personal-gmail me@gmail.com" "purelymail jay@example.org") (map test-user:element-text (mail-test/screens:elements "mail-account-name")))
  (check-equal? (make-list 2 "init.ss names this account, so it is changed there") (texts "hint"))
  (check-equal? '("Inbox" "Inbox" "Add account…") (buttons))
  (check-equal? with-accounts (car (last-pair (mail-test/screens:lines))))
  (mail-test/screens:goto! "purelymail")
  (for-each
    (lambda (key) (check-equal? "init.ss names purelymail, so it is changed there" (mail-test/screens:refused-by key)))
    '("p" "t" "c" "D"))
  (check-equal? "There is no account whose mail to move" (mail-test/screens:refused-by "f")))

(test "a missing account's folder keeps the accounts in place of an empty inbox, and names the command that makes it"
  (mail-test/maildir:notmuch-config!)
  (for-each (lambda (file) (mail-test/maildir:write-file! (mail-test/maildir:home file) "")) '(".mbsyncrc" ".msmtprc"))
  (mail:mail)
  (check-equal? "*mail accounts*" (mail-test/screens:shown-name))
  (test-user:settle)
  (check (exists (lambda (l) (mail-test/maildir:contains? l "Make it: mkdir -p ~/Mail/purelymail")) (wrong))))

(test "with everything right the first M-x mail indexes what is there and shows the inbox"
  (mail-test/maildir:sample!)
  (mail-test/maildir:run! "rm" "-rf" (string-append (mail-test/maildir:mail-root) "/.notmuch"))
  (mail:mail)
  (check-equal? "*mail: inbox*" (mail-test/screens:shown-name))
  (check (member "Dan Report" (mail-test/screens:lines))))

(define (problem-line) (car (mail-test/screens:lines)))

(test "RET on an account, or its button, opens its inbox alone"
  (mail:accounts)
  (test-user:settle)
  (mail-test/screens:goto! "purelymail")
  (mail-test/screens:press-until-shown! "RET" "*mail: purelymail inbox*")
  (check (member "Dan Report" (mail-test/screens:lines)))
  (check-equal? #f (member "Gail Gmail hello" (mail-test/screens:lines)))
  (mail-test/screens:press-until-shown! "q" "*mail accounts*")
  (test-user:click! (mail-test/screens:view) (mail-test/screens:position-of (mail-test/screens:shown) "Inbox"))
  (mail-test/screens:wait-until (lambda () (equal? "*mail: personal-gmail inbox*" (mail-test/screens:shown-name))))
  (mail-test/screens:press-until-shown! "q" "*mail accounts*")
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*"))

(test "a problem that leaves the inbox readable is one line above it, which RET opens and g there takes away"
  (mail-test/maildir:notmuch-config! (cons 'synchronize-flags "false") (cons 'other-email "me@gmail.com"))
  (mail:mail)
  (check-equal? '("Mail set-up: 2 problems" "Frank Re: Re: plans") (list-head (mail-test/screens:lines) 2))
  (check-equal? "Frank Re: Re: plans" (mail-test/screens:line-at-point))
  (mail-test/maildir:notmuch-config! (cons 'synchronize-flags "false"))
  (mail:mail)
  (check-equal? "Mail set-up: 1 problem" (problem-line))
  (mail-test/screens:goto! "Mail set-up")
  (mail-test/screens:press-until-shown! "RET" "*mail accounts*")
  (mail-test/screens:wait-until (lambda () (fx= 1 (length (wrong)))))
  (mail-test/maildir:notmuch-config!)
  (mail-test/screens:press-until! "g" (lambda () (null? (wrong))))
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*")
  (mail-test/screens:wait-until (lambda () (equal? "Frank Re: Re: plans" (problem-line)))))

(test "a program that does not run is a line, and notmuch gone shows the accounts in place of the inbox"
  (options:set! mail/sync:command '("no-such-mbsync"))
  (mail:mail)
  (check-equal? "Mail set-up: 1 problem" (problem-line))
  (mail/list:refresh! (mail-test/screens:shown))
  (options:set! mail/store:notmuch-program "no-such-notmuch")
  (mail:mail)
  (check-equal? "*mail accounts*" (mail-test/screens:shown-name))
  (test-user:settle)
  (check-equal? '("no-such-notmuch is not installed. It finds mail; your system's notmuch package has it" "no-such-mbsync is not installed") (wrong))
  (options:unset! mail/store:notmuch-program)
  (stub-mbsync! "exit 0\n"))

(define (synced! keys)
  (test-user:press! keys)
  (test-runner:wait-until (lambda () (not (mail/sync:running?))))
  (test-user:settle))

(test "when a fetch ends the accounts are checked again, their folders now among the checks, and a failure is a line until one goes well"
  (mail-test/screens:press-until! "g" (lambda () (null? (wrong))))
  (mail-test/maildir:run! "rm" "-r" (string-append (mail-test/maildir:mail-root) "/purelymail/Junk"))
  (synced! "G")
  (mail-test/screens:wait-until (lambda () (fx= 1 (length (wrong)))))
  (check (mail-test/maildir:contains? (car (wrong)) "purelymail: it has no folder Junk for spam."))
  (mail-test/maildir:make-folder! "purelymail/Junk")
  (stub-mbsync! "printf 'Error: \\342\\200\\256nope' >&2; exit 1\n")
  (synced! "G")
  (mail-test/screens:wait-until (lambda () (equal? '("The last sync failed: Error: nope. *mail-sync* holds all it said, and G tries again") (wrong))))
  (check-equal? "Mail sync failed: Error: nope" (echo-area:current-message))
  (mail:mail)
  (check-equal? "Mail set-up: 1 problem" (problem-line))
  (stub-mbsync! "exit 0\n")
  (synced! "G")
  (mail-test/screens:wait-until (lambda () (string=? "Frank Re: Re: plans" (problem-line)))))
