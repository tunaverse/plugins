#!tuna
(import (tuna) (test) (test-runner) (plugins) (processes) (mail-test maildir) (mail-test server))

(mail-test/maildir:require-programs! '("notmuch" "mbsync" "dovecot" "openssl" "python3"))
(mail-test/server:require-sessions!)
(mail-test/server:start! '(("robin.vale@gmail.com" . "secret")))
(for-each (lambda (f) (mail-test/server:make-folder! "robin.vale@gmail.com" f))
          '("[Gmail]/All Mail" "[Gmail]/Drafts" "[Gmail]/Trash" "[Gmail]/Spam"))
(mail-test/server:deliver! "robin.vale@gmail.com"
  (mail-test/maildir:simple-message "own@x" "Ann <ann@example.net>" "robin.vale@gmail.com" "Not the test's" "Sun, 01 Nov 2026 09:00:00 +0000"))

(define tests (string-append (path-parent (path-parent (module-file '(mail)))) "/tests"))

(define (python code)
  (let-values ([(status output errors)
                (processes:run "python3" (list "-B" "-c" (string-append "import sys\nsys.path.insert(0, sys.argv[1])\nscript = __import__('gmail-account')\n" code) tests)
                  #f (processes:options [separate-stderr #t]))])
    (check-equal? '(0 "") (list status (utf8->string errors)))
    (utf8->string output)))

(test "mbsync is given the server the script reads, with a certificate or without"
  (check-equal? "Host imap.corp.example Port 1993 "
    (python "sys.argv = ['x', 'you@corp.example', '--password-command', 'echo x', '--host', 'imap.corp.example', '--port', '1993']
print(*[l for l in script.mbsyncrc(script.options()).splitlines() if l.startswith(('Host ', 'Port ', 'CertificateFile '))], end=' ')")))

(test "mail that arrives is no failure; a message that goes, moves or gets a mark is"
  (check-equal? "[] [('INBOX', 'a@x', ())] [('INBOX', 'a@x', ())] [('INBOX', 'a@x', ())]"
    (python "import io, contextlib
before = {'INBOX': [('a@x', ())], 'Trash': []}
def gone(after):
    with contextlib.redirect_stdout(io.StringIO()):
        return script.changed_others(before, after)
print(gone({'INBOX': [('a@x', ()), ('new@x', ())], 'Trash': []}), gone({'INBOX': [], 'Trash': []}), gone({'INBOX': [], 'Trash': [('a@x', ())]}),
      gone({'INBOX': [('a@x', ('Seen',))], 'Trash': []}), end='')")))

(test "with Gmail's example set to sync both ways, each act and its undo reach the server, and no other message changes"
  (let-values ([(status output errors)
                (processes:run "python3"
                  (list (string-append tests "/gmail-account.py")
                    "robin.vale@gmail.com" "--password-command" "echo secret" "--host" "127.0.0.1" "--port" (number->string (mail-test/server:port))
                    "--certificate" (mail-test/server:folder "cert.pem") "--tuna" (car (command-line)) "--kernel-source" (format "~s" (plugins:kernel-source)) "--runs" "1")
                  #f (processes:options [separate-stderr #t]))])
    (display (utf8->string output))
    (check-equal? '(0 "") (list status (utf8->string errors)))))

(mail-test/server:stop!)
