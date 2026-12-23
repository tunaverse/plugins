(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (views) (options) (tables) (buffers) (document) (layout)
        (echo-area) (plugins) (mail) (mail store) (mail sync) (mail list) (mail setup) (mail-test maildir) (mail-test screens))

(mail-test/maildir:require-programs! '("notmuch"))

(define (stub-mbsync! script)
  (let ([path (mail-test/maildir:home "bin" "mbsync")])
    (mail-test/maildir:write-file! path (string-append "#!/bin/sh\n[ \"$1\" = --version ] && { echo 'isync 1.5.1'; exit 0; }\n" script))
    (mail-test/maildir:run! "chmod" "+x" path)
    (options:set! mail/sync:command (list path "-V" "--all"))))

(define (wrong)
  (map test-user:element-text
       (filter (lambda (e) (equal? "false" (test-user:element-attribute e "data-ok"))) (mail-test/screens:elements "mail-setup-check"))))

(define hint "g checks again. G fetches mail once every line is right")

(define (example-lines) (mail-test/screens:lines))

(define (starts? s start)
  (and (fx>= (string-length s) (string-length start)) (string=? start (substring s 0 (string-length start)))))

(define examples (string-append (path-parent (path-parent (module-file '(mail)))) "/examples/"))

(define (follow! link name)
  (test-user:click! (mail-test/screens:view) (mail-test/screens:position-of (mail-test/screens:shown) link))
  (mail-test/screens:wait-until (lambda () (equal? name (mail-test/screens:shown-name)))))

(test "M-x mail with nothing set up shows what is missing, a line a check, and how to mend each"
  (stub-mbsync! "exit 0\n")
  (mail-test/maildir:stub-msmtp!)
  (mail:mail)
  (check-equal? "*mail set-up*" (mail-test/screens:shown-name))
  (test-user:settle)
  (check-equal? "Mail set-up" (car (mail-test/screens:lines)))
  (check-equal? '(h1) (map car (mail-test/screens:elements "mail-setup-title")))
  (check-equal? hint (car (last-pair (mail-test/screens:lines))))
  (check-equal?
    '("✗init.ss names no mail account. Examples: Gmail, another provider"
      "✗~/.notmuch-config is missing. Examples: Gmail, another provider"
      "✗~/.mbsyncrc is missing. Examples: Gmail, another provider"
      "✗~/.msmtprc is missing. Examples: Gmail, another provider")
    (wrong)))

(test "a missing file's link shows the example, under the command that copies it and the one that stores the password"
  (mail-test/screens:goto! "~/.mbsyncrc")
  (let* ([b (mail-test/screens:shown)] [at (mail-test/screens:position-of b "~/.mbsyncrc")])
    (views:set-point! (mail-test/screens:view)
      (fx+ at (mail-test/screens:position-of (buffers:make "rest" (buffers:text-between (buffers:document b) at (document:length (buffers:document b)))) "Gmail"))))
  (mail-test/screens:press-until-shown! "RET" "*mail example: gmail/mbsyncrc*")
  (let ([text (example-lines)] [file (mail-test/maildir:split-lines (utf8->string (mail-test/maildir:read-file (string-append examples "gmail/mbsyncrc"))))])
    (check-equal? (format "cp -i '~agmail/mbsyncrc' ~~/.mbsyncrc" examples) (car text))
    (check (member (cadr text)
             '("secret-tool store --label=\"mail gmail\" service mail account gmail" "security add-generic-password -s mail -a gmail -w")))
    (check (member (string-append "#   " (cadr text)) file))
    (check-equal? file (list-tail text 3)))
  (check (buffers:read-only? (mail-test/screens:shown)))
  (mail-test/screens:press-until-shown! "q" "*mail set-up*"))

(test "the command above an example puts the file where its check looks for it"
  (follow! "another provider" "*mail example: imap/init.ss*")
  (check (starts? (car (example-lines)) "Write this in "))
  (check (mail-test/maildir:contains? (car (example-lines)) "init.ss in place of its line for mail, then restart Tuna: M-x ending:restart-tuna"))
  (mail-test/screens:press-until-shown! "q" "*mail set-up*")
  (mail-test/maildir:use-accounts!)
  (mail-test/screens:press-until! "g" (lambda () (fx= 3 (length (wrong)))))
  (follow! "another provider" "*mail example: imap/notmuch-config*")
  (mail-test/maildir:run! "sh" "-c" (car (example-lines)))
  (mail-test/screens:press-until-shown! "q" "*mail set-up*")
  (follow! "another provider" "*mail example: imap/notmuch-config*")
  (mail-test/screens:press-until-shown! "q" "*mail set-up*")
  (mail-test/screens:press-until! "g" (lambda () (not (exists (lambda (l) (starts? l "✗~/.notmuch-config")) (wrong)))))
  (follow! "another provider" "*mail example: imap/mbsyncrc*")
  (mail-test/maildir:run! "sh" "-c" (car (example-lines)))
  (mail-test/screens:press-until-shown! "q" "*mail set-up*")
  (mail-test/screens:press-until! "g" (lambda () (not (exists (lambda (l) (starts? l "✗~/.mbsyncrc")) (wrong)))))
  (follow! "another provider" "*mail example: imap/msmtprc*")
  (mail-test/maildir:run! "sh" "-c" (car (example-lines)))
  (mail-test/screens:press-until-shown! "q" "*mail set-up*")
  (mail-test/screens:press-until! "g" (lambda () (not (exists (lambda (l) (mail-test/maildir:contains? l "msmtprc")) (wrong))))))

(test "a missing account's folder keeps the set-up in place of an empty inbox, and names the command that makes it"
  (mail:mail)
  (check-equal? "*mail set-up*" (mail-test/screens:shown-name))
  (check (exists (lambda (l) (mail-test/maildir:contains? l "Make it: mkdir -p ~/Mail/purelymail")) (wrong))))

(test "with every line right the first M-x mail indexes what is there and shows the inbox"
  (mail-test/maildir:sample!)
  (mail-test/maildir:run! "rm" "-rf" (string-append (mail-test/maildir:mail-root) "/.notmuch"))
  (mail:mail)
  (check-equal? "*mail: inbox*" (mail-test/screens:shown-name))
  (check (member "Dan Report" (mail-test/screens:lines))))

(define (problem-line) (car (mail-test/screens:lines)))

(test "a problem that leaves the inbox readable is one line above it, which RET opens and g there takes away"
  (mail-test/maildir:notmuch-config! (cons 'synchronize-flags "false") (cons 'other-email "me@gmail.com"))
  (mail:mail)
  (check-equal? '("Mail set-up: 2 problems" "Frank Re: Re: plans") (list-head (mail-test/screens:lines) 2))
  (check-equal? "Frank Re: Re: plans" (mail-test/screens:line-at-point))
  (mail-test/maildir:notmuch-config! (cons 'synchronize-flags "false"))
  (mail:mail)
  (check-equal? "Mail set-up: 1 problem" (problem-line))
  (mail-test/screens:goto! "Mail set-up")
  (mail-test/screens:press-until-shown! "RET" "*mail set-up*")
  (check-equal? 1 (length (wrong)))
  (mail-test/maildir:notmuch-config!)
  (mail-test/screens:press-until! "g" (lambda () (null? (wrong))))
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*")
  (check-equal? "Frank Re: Re: plans" (problem-line)))

(test "a program that does not run is a line, and notmuch gone shows the set-up in place of the inbox"
  (options:set! mail/sync:command '("no-such-mbsync"))
  (mail:mail)
  (check-equal? "Mail set-up: 1 problem" (problem-line))
  (mail/list:refresh! (mail-test/screens:shown))
  (options:set! mail/store:notmuch-program "no-such-notmuch")
  (mail:mail)
  (check-equal? "*mail set-up*" (mail-test/screens:shown-name))
  (test-user:settle)
  (check-equal? '("✗no-such-notmuch is not installed; install your system's notmuch package" "✗no-such-mbsync is not installed") (wrong))
  (options:unset! mail/store:notmuch-program)
  (stub-mbsync! "exit 0\n"))

(test "with mail there but no account named the set-up shows"
  (for-each (lambda (e) (tables:remove! mail/store:accounts (car e))) (tables:entries mail/store:accounts))
  (mail:mail)
  (check-equal? "*mail set-up*" (mail-test/screens:shown-name))
  (mail-test/maildir:use-accounts!)
  (mail-test/screens:press-until! "g" (lambda () (null? (wrong)))))

(define (synced! keys)
  (test-user:press! keys)
  (test-runner:wait-until (lambda () (not (mail/sync:running?))))
  (test-user:settle))

(test "when a fetch ends the set-up is checked again, its folders now among the checks, and its failure is a line until one goes well"
  (mail-test/maildir:run! "rm" "-r" (string-append (mail-test/maildir:mail-root) "/purelymail/Junk"))
  (synced! "G")
  (mail-test/screens:wait-until (lambda () (fx= 1 (length (wrong)))))
  (check (mail-test/maildir:contains? (car (wrong)) "purelymail: it has no folder Junk for spam."))
  (mail-test/maildir:make-folder! "purelymail/Junk")
  (stub-mbsync! "printf 'Error: \\342\\200\\256nope' >&2; exit 1\n")
  (synced! "G")
  (mail-test/screens:wait-until (lambda () (equal? '("✗The last sync failed: Error: nope. *mail-sync* holds all it said, and G tries again") (wrong))))
  (check-equal? "Mail sync failed: Error: nope" (echo-area:current-message))
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*")
  (check-equal? "Mail set-up: 1 problem" (problem-line))
  (stub-mbsync! "exit 0\n")
  (synced! "G")
  (mail-test/screens:wait-until (lambda () (string=? "Frank Re: Re: plans" (problem-line)))))
