(import (tuna) (test) (test-runner) (tables) (options) (mail store) (mail sync) (mail-test maildir))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)

(define (seen checks)
  (map (lambda (c) (list (mail/store:check-ok? c) (mail/store:check-text c) (mail/store:check-example c))) checks))

(define (wrong checks) (filter (lambda (c) (not (car c))) (seen checks)))

(define (stub! name script)
  (let ([path (mail-test/maildir:home "bin" name)])
    (mail-test/maildir:write-file! path (string-append "#!/bin/sh\n" script))
    (mail-test/maildir:run! "chmod" "+x" path)
    path))

(define (failure-message thunk)
  (guard (c [(mail/store:failed-condition? c) (condition-message c)]) (thunk) 'no-failure))

(define version
  (let ([line (mail-test/maildir:notmuch "--version")]) (substring line 0 (fx- (string-length line) 1))))

(test "with everything right each check says what is right, and no folder of a role is looked for before a sync"
  (mail-test/maildir:run! "rm" "-r" (string-append (mail-test/maildir:mail-root) "/purelymail/Junk"))
  (check-equal?
    (list (list #t (string-append version " is installed") #f)
          '(#t "init.ss names 2 accounts, personal-gmail, purelymail" #f)
          '(#t "~/.notmuch-config: mail is under ~/Mail" #f)
          '(#t "personal-gmail: its folder ~/Mail/personal-gmail is there" #f)
          '(#t "purelymail: its folder ~/Mail/purelymail is there" #f))
    (seen (mail/store:checks #f))))

(test "after a sync, a role whose folder does not exist is wrong, naming the folders that do"
  (check-equal?
    '((#f "purelymail: it has no folder Junk for spam. Name the right one in init.ss, as [folders [spam \"NAME\"]]. It has Archive, Drafts, INBOX, Sent, Trash" #f))
    (wrong (mail/store:checks #t)))
  (check (member '(#t "personal-gmail: each of its folders is there" #f) (seen (mail/store:checks #t)))))

(test "folders inside folders are named with their path"
  (tables:set! mail/store:accounts "personal-gmail"
    (mail/store:account [maildir "personal-gmail"] [addresses "me@gmail.com"] [preset gmail] [folders [trash "[Gmail]/Bin"]]))
  (check-equal?
    '((#f "personal-gmail: it has no folder [Gmail]/Bin for trash. Name the right one in init.ss, as [folders [trash \"NAME\"]]. It has INBOX, [Gmail]/All Mail, [Gmail]/Drafts, [Gmail]/Spam, [Gmail]/Trash" #f))
    (filter (lambda (c) (mail-test/maildir:contains? (cadr c) "gmail")) (wrong (mail/store:checks #t))))
  (mail-test/maildir:use-accounts!))

(test "a folder that may not be read is a wrong check, and nothing raises"
  (let ([folder (string-append (mail-test/maildir:mail-root) "/purelymail/Trash")])
    (mail-test/maildir:run! "chmod" "000" folder)
    (let ([texts (map cadr (wrong (mail/store:checks #t)))])
      (mail-test/maildir:run! "chmod" "755" folder)
      (check-equal? (list (format "purelymail: a folder cannot be read: failed for ~a: permission denied" folder)) texts))))

(define (make-it-commands)
  (map (lambda (c) (after (cadr c) "Make it: ")) (wrong (mail/store:checks #f))))

(define (after s part)
  (let loop ([i 0])
    (let ([end (fx+ i (string-length part))])
      (if (string=? part (substring s i end)) (substring s end (string-length s)) (loop (fx+ i 1))))))

(test "the command for a missing folder makes that folder, whatever its name holds"
  (for-each
    (lambda (maildir)
      (tables:set! mail/store:accounts "purelymail" (mail/store:account [maildir maildir] [addresses "jay@example.org"]))
      (let ([commands (make-it-commands)])
        (check-equal? 1 (length commands))
        (mail-test/maildir:run! "sh" "-c" (car commands))
        (check-equal? '() (wrong (mail/store:checks #f)))))
    '("Work Mail" "Dee's $HOME; mail" "Büro/work-2"))
  (tables:set! mail/store:accounts "purelymail" (mail/store:account [maildir "Work Two"] [addresses "jay@example.org"]))
  (check-equal? '("mkdir -p ~/'Mail/Work Two'") (make-it-commands))
  (mail-test/maildir:use-accounts!))

(test "a maildir that starts with ~ is wrong, with the name to write"
  (tables:set! mail/store:accounts "purelymail"
    (mail/store:account [maildir "~/Mail/purelymail"] [addresses "jay@example.org"]))
  (check-equal?
    '((#f "purelymail: its maildir ~/Mail/purelymail starts with ~; name the folder under ~/Mail alone, as \"purelymail\"" #f))
    (wrong (mail/store:checks #f)))
  (mail-test/maildir:use-accounts!))

(test "with no notmuch configuration one check is wrong, a read says the same, and the file is seen once it is there"
  (let ([path (mail-test/maildir:home ".notmuch-config")])
    (delete-file path)
    (check-equal? '((#f "~/.notmuch-config is missing" "notmuch-config")) (wrong (mail/store:checks #t)))
    (check-equal? "~/.notmuch-config is missing" (failure-message (lambda () (mail/store:search "*" 10 #f))))
    (mail-test/maildir:write-file! path "path=/nowhere\n")
    (check-equal? '((#f "notmuch cannot read ~/.notmuch-config" "notmuch-config")) (wrong (mail/store:checks #f)))
    (mail-test/maildir:notmuch-config!)
    (check (pair? (mail/store:search "*" 10 #f)))
    (check-equal? '() (wrong (mail/store:checks #f)))))

(test "with no account the example for init.ss is offered"
  (tables:remove! mail/store:accounts "personal-gmail")
  (tables:remove! mail/store:accounts "purelymail")
  (check-equal? '((#f "init.ss names no mail account" "init.ss")) (wrong (mail/store:checks #f)))
  (mail-test/maildir:use-accounts!))

(test "a notmuch that is missing, or that does not run, is a wrong check and nothing raises"
  (options:set! mail/store:notmuch-program "no-such-notmuch")
  (check-equal? '((#f "no-such-notmuch is not installed; install your system's notmuch package" #f)) (wrong (mail/store:checks #t)))
  (let ([path (stub! "notmuch-dead" "echo 'libtalloc.so.2: cannot open shared object file' >&2\nexit 127\n")])
    (options:set! mail/store:notmuch-program path)
    (check-equal? (list (list #f (format "~a does not run: libtalloc.so.2: cannot open shared object file" path) #f))
      (wrong (mail/store:checks #t))))
  (let ([path (stub! "notmuch-other" "")])
    (mail-test/maildir:write-file! path "\x7f;not a program")
    (options:set! mail/store:notmuch-program path)
    (check-equal? 1
      (length
        (test-runner:reports-during
          (lambda () (check-equal? #t (guard (c [(mail/store:failed-condition? c) #t]) (mail/store:search "*" 10 #f)))))))
    (check (mail-test/maildir:contains? (cadar (wrong (mail/store:checks #t))) (string-append path " does not run: "))))
  (options:unset! mail/store:notmuch-program))

(test "mbsync's program and file are checked by the module that runs them"
  (options:set! mail/sync:command (list (stub! "mbsync" "echo 'isync 1.5.1'\n") "--all"))
  (check-equal? '((#t "isync 1.5.1 is installed" #f) (#f "~/.mbsyncrc is missing" "mbsyncrc")) (seen (mail/sync:checks)))
  (mail-test/maildir:write-file! (mail-test/maildir:home ".mbsyncrc") "")
  (check-equal? '(#t "~/.mbsyncrc is there" #f) (cadr (seen (mail/sync:checks))))
  (options:set! mail/sync:command (list (stub! "mbsync" "echo oops >&2\nexit 127\n") "--config" "/etc/mbsyncrc" "--all"))
  (check-equal? (list (list #f (format "~a does not run: it exited with code 127" (mail-test/maildir:home "bin" "mbsync")) #f))
    (seen (mail/sync:checks)))
  (options:set! mail/sync:command '("no-such-sync"))
  (check-equal? '((#f "no-such-sync is not installed" #f)) (seen (mail/sync:checks)))
  (options:set! mail/sync:command #f)
  (check-equal? '() (mail/sync:checks))
  (options:unset! mail/sync:command))

;; Last, since a variable set in the environment cannot be removed.
(test "the notmuch configuration named is the one notmuch looks for, its profile's when one is set"
  (let ([own (mail-test/maildir:home ".notmuch-config")])
    (putenv "NOTMUCH_PROFILE" "travel")
    (check-equal? '((#f "~/.notmuch-config.travel is missing" "notmuch-config")) (wrong (mail/store:checks #f)))
    (rename-file own (string-append own ".travel"))
    (check (member '(#t "~/.notmuch-config.travel: mail is under ~/Mail" #f) (seen (mail/store:checks #f))))
    (let ([xdg (mail-test/maildir:home ".config" "notmuch" "travel" "config")])
      (mail-test/maildir:run! "mkdir" "-p" (path-parent xdg))
      (rename-file (string-append own ".travel") xdg)
      (check (member '(#t "~/.config/notmuch/travel/config: mail is under ~/Mail" #f) (seen (mail/store:checks #f))))
      (rename-file xdg own))))
