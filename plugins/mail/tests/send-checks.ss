(import (tuna) (test) (test-runner) (tables) (options) (mail store) (mail send) (mail-test maildir))

(mail-test/maildir:require-programs! '("msmtp"))
(mail-test/maildir:use-accounts!)

(define file (mail-test/maildir:home ".msmtprc"))

(define asked (mail-test/maildir:home "asked"))

(define (write! text)
  (mail-test/maildir:write-file! file text)
  (mail-test/maildir:run! "chmod" "600" file))

(define (account name from)
  (format "account ~a\nhost smtp.none.example\nauth on\nfrom ~a\nuser x\npasswordeval \"touch ~a; echo x\"\n\n" name from asked))

(define (seen)
  (let ([checks (mail/send:checks)])
    (check (mail/store:check-ok? (car checks)))
    (check (mail-test/maildir:starts-with? (mail/store:check-text (car checks)) "msmtp version "))
    (map (lambda (c) (list (mail/store:check-ok? c) (mail/store:check-text c) (mail/store:check-example c))) (cdr checks))))

(test "no settings of msmtp's is wrong, with an example"
  (check-equal? '((#f "~/.msmtprc is missing" "msmtprc")) (seen)))

(test "each address needs an account that sends from it, a pattern or another case too, and asking runs no command for a password"
  (write! (string-append (account "gmail" "ME@gmail.com") (account "work" "*@example.org")))
  (check-equal? '((#t "~/.msmtprc has an account for each of your addresses" #f)) (seen))
  (write! (string-append (account "gmail" "me@gmail.com") (account "work" "jay@example.org") "account default : work\n"))
  (check-equal? '((#f "~/.msmtprc has no account that sends from hello@example.org; add one with the line: from hello@example.org" "msmtprc")) (seen))
  (check-equal? #f (file-exists? asked)))

(test "settings msmtp refuses are wrong, with its reason, once"
  (write! "account x\nnonsense\n")
  (let ([found (seen)])
    (check-equal? 1 (length found))
    (check (mail-test/maildir:contains? (cadar found) "unknown command nonsense")))
  (write! "account x\nhost h\nfrom jay@example.org\npassword secret\n")
  (mail-test/maildir:run! "chmod" "644" file)
  (check (mail-test/maildir:contains? (cadar (seen)) "must have no more than user read/write permissions")))

(test "a file the program is told of is the one asked about"
  (write! "")
  (rename-file file (mail-test/maildir:home "other"))
  (mail-test/maildir:write-file! (mail-test/maildir:home "other") (account "all" "*"))
  (mail-test/maildir:run! "chmod" "600" (mail-test/maildir:home "other"))
  (options:set! mail/send:program (list "msmtp" (string-append "--file=" (mail-test/maildir:home "other"))))
  (check-equal? '((#t "msmtp has an account for each of your addresses" #f)) (seen))
  (options:unset! mail/send:program))

(test "a program that is missing, or does not run, is wrong, and nothing more is asked of it"
  (options:set! mail/send:program '("no-such-msmtp"))
  (check-equal? '("no-such-msmtp is not installed; install your system's msmtp package, which sends mail") (map mail/store:check-text (mail/send:checks)))
  (let ([path (mail-test/maildir:home "dead")])
    (mail-test/maildir:write-file! path "#!/bin/sh\necho 'cannot load libgsasl' >&2\nexit 127\n")
    (mail-test/maildir:run! "chmod" "+x" path)
    (options:set! mail/send:program (list path))
    (check-equal? (list (format "~a does not run: cannot load libgsasl" path)) (map mail/store:check-text (mail/send:checks))))
  (options:unset! mail/send:program))

(define (example name)
  (utf8->string (mail-test/maildir:read-file (format "~a/examples/~a/msmtprc" (path-parent (path-parent (module-file '(mail)))) name))))

(test "each example passes the check for its own address, copied as it is"
  (for-each
    (lambda (name address)
      (for-each (lambda (e) (tables:remove! mail/store:accounts (car e))) (tables:entries mail/store:accounts))
      (tables:set! mail/store:accounts name (mail/store:account [maildir "x"] [addresses address]))
      (mail-test/maildir:write-file! file (example name))
      (mail-test/maildir:run! "chmod" "644" file)
      (check-equal? '((#t "~/.msmtprc has an account for each of your addresses" #f)) (seen)))
    '("gmail" "imap") '("robin.vale@gmail.com" "robin@work.example")))
