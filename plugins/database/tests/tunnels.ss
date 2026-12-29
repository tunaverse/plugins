#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (processes) (database driver) (database session) (database definitions) (database reach)
        (database connections) (database-test server) (database-test listener))

(define mac? (and (memq (machine-type) '(ta6osx tarm64osx)) #t))

;; macOS's own sshd drops a login it was not started by the system to serve,
;; so a server of the test's own takes Homebrew's or MacPorts'.
(define sshd
  (find file-exists? (if mac? '("/opt/homebrew/opt/openssh/sbin/sshd" "/opt/local/sbin/sshd") '("/usr/sbin/sshd" "/usr/bin/sshd"))))

;; The client a Mac's user has, though a newer one may be first on PATH.
(define ssh (if mac? "/usr/bin/ssh" (processes:program-path "ssh")))

(unless (and sshd ssh (processes:program-path "ssh-keygen"))
  (test-runner:skip-file (if mac? "there is no OpenSSH server from Homebrew or MacPorts" "ssh's client and server are not installed")))
(database-test/server:start-postgres!)
(database-test/server:psql "postgres" "create database shop" "\\c shop")

(define (home name) (string-append (getenv "HOME") "/" name))

(define (write-file! path . lines)
  (delete-file path #f)
  (call-with-output-file path (lambda (p) (for-each (lambda (line) (put-string p line) (newline p)) lines))))

(define (run! program . arguments)
  (let-values ([(status output errors) (processes:run program arguments #f (processes:options [separate-stderr #t]))])
    (unless (eqv? status 0) (error 'tunnels (utf8->string errors)))
    (utf8->string output)))

(define (key! name phrase) (run! "ssh-keygen" "-q" "-t" "ed25519" "-N" phrase "-C" "test" "-f" (home name)) (call-with-input-file (home (string-append name ".pub")) get-line))

;; A server for one login on ssh's own standard input, so no port is
;; taken, and a client that reads this home's files and not the user's.
(define host-key (key! "host" ""))
(define authorized (list (key! "plain" "") (key! "locked" "open sesame")))
(apply write-file! (home "authorized") authorized)
(chmod (home "authorized") #o600)
(write-file! (home "sshd_config") (string-append "HostKey " (home "host")) (string-append "AuthorizedKeysFile " (home "authorized")) "StrictModes no" "UsePAM no" "PidFile none"
  "PasswordAuthentication no" "KbdInteractiveAuthentication no")
(write-file! (home "known") (string-append "* " host-key))
(write-file! (home "ssh_config")
  "Host bastion locked stranger" (format "  ProxyCommand ~a -i -f ~a" sshd (home "sshd_config")) (string-append "  UserKnownHostsFile " (home "known"))
  "  GlobalKnownHostsFile none" "  IdentitiesOnly yes" "  IdentityAgent none"
  ;; What a user's own file may have, and a tunnel must not take.
  "  ControlMaster auto" (string-append "  ControlPath " (home "shared")) "  RequestTTY yes" "  LocalCommand touch /nonexistent"
  "Host bastion" (string-append "  IdentityFile " (home "plain")) "Host locked" (string-append "  IdentityFile " (home "locked")) "Host stranger" "  IdentityFile none")
(mkdir (home "bin"))
(write-file! (home "bin/ssh") "#!/bin/sh" (format "exec ~a -F ~a \"$@\"" ssh (home "ssh_config")))
(chmod (home "bin/ssh") #o755)
(putenv "PATH" (string-append (home "bin") ":" (getenv "PATH")))

(define (through computer)
  (database/connections:open
    (database/definitions:make computer 'postgres (database-test/server:settings "shop") (list 'ssh computer) #f 'file)))

(define (ended session)
  (let ([ending #f])
    (database/session:start! session #f (lambda (link tell) (vector-ref (car (link-query link "select current_database()")) 0)) (lambda (how detail) (set! ending (list how detail))))
    (test-runner:wait-until (lambda () ending))
    (if (eq? 'lost (car ending)) (failure-message (cadr ending)) (caadr ending))))

(define (tunnels) (filter (lambda (p) (string=? "ssh" (car (processes:command-line p)))) (processes:all)))

(define (folders)
  (let ([parent (or (getenv "XDG_RUNTIME_DIR") "/tmp")] [start "tuna-database-"])
    (filter (lambda (name) (and (> (string-length name) 29) (string=? start (substring name 0 14)) (not (char=? #\t (string-ref name 14)))))
            (if (file-directory? parent) (directory-list parent) '()))))

(define folders-before (folders))
(define (own-folders) (filter (lambda (name) (not (member name folders-before))) (folders)))

(define (close! c)
  (database/connections:close! c)
  (test-runner:wait-until (lambda () (null? (tunnels)))))

(test "both sessions of a connection, and another database's, go through one ssh, which ends with the last"
  (let* ([c (through "bastion")])
    (check-equal? "shop" (ended (database/connections:rows c)))
    (check-equal? "shop" (ended (database/connections:lookups c)))
    (let ([other (database/connections:open (database/connections:definition c) "postgres")])
      (check-equal? "postgres" (ended (database/connections:rows other)))
      (check-equal? '(1 1) (list (length (tunnels)) (length (own-folders))))
      (database/connections:close! c)
      (for-each database/session:wait-closed (database/connections:sessions c))
      (check-equal? "postgres" (ended (database/connections:rows other)))
      (close! other)
      (check-equal? '() (own-folders))
      (check (not (file-exists? (home "shared")))))))

(test "when ssh ends the connection is lost, and asked again it goes through a new one"
  (let* ([c (through "bastion")] [s (database/connections:rows c)])
    (ended s)
    (processes:stop! (car (tunnels)))
    (test-runner:wait-until (lambda () (null? (tunnels))))
    (check (string? (ended s)))
    (check-equal? 'lost (database/session:state s))
    (database/connections:reopen! c)
    (check-equal? "shop" (ended s))
    (close! c)))

(test "what ssh asks, Tuna asks"
  (let ([asked '()])
    (options:set! ask:password-reader (lambda (question) (set! asked (cons question asked)) "open sesame"))
    (let ([c (through "locked")])
      (check-equal? "shop" (ended (database/connections:rows c)))
      (check-equal? (list (format "Enter passphrase for key '~a': " (home "locked"))) asked)
      (close! c))))

(test "why ssh could not log in is why there is no connection, and nothing of it is left"
  (let* ([c (through "stranger")] [message (ended (database/connections:rows c))])
    (check-equal? "ssh to stranger: " (substring message 0 17))
    (check-equal? '(() ()) (list (tunnels) (own-folders)))
    (close! c)))

(test "a connection closed while ssh asks ends it"
  (options:set! ask:password-reader (lambda (question) (suspend (lambda (resume) (void)))))
  (let ([c (through "locked")])
    (database/session:start! (database/connections:rows c) #f (lambda (link tell) (void)) (lambda (how detail) (void)))
    (test-runner:wait-until (lambda () (pair? (tunnels))))
    (close! c)
    (test-runner:wait-until (lambda () (null? (own-folders))))))

(test "a tunnel's socket is in a folder no one else may enter"
  (let* ([t (database/reach:open-tunnel "bastion" database-test/server:folder "5432")] [mode (fxand #o777 (get-mode (database/reach:tunnel-host t)))])
    (check-equal? '(#o700 #t) (list mode (database/reach:tunnel-open? t)))
    (database/reach:close-tunnel! t)
    (check-equal? #f (database/reach:tunnel-open? t))
    (test-runner:wait-until (lambda () (null? (own-folders))))))

(define (why-not settings)
  (let ([c (database/connections:open (database/definitions:make "refused" 'postgres settings '(ssh "bastion") #f 'file))])
    (let ([why (ended (database/connections:rows c))])
      (close! c)
      why)))

;; libpq encrypts nothing over the socket ssh makes, and says nothing of
;; it, and an address of its own takes it past the socket.
(test "encryption that is required is not given up in silence beyond ssh, and no variable leads past ssh"
  (for-each
    (lambda (mode)
      (check-equal? "Encryption cannot be required through SSH: from bastion on, the connection to db.internal would not be encrypted"
        (why-not (list (cons "host" "db.internal") (cons "sslmode" mode)))))
    '("require" "verify-full"))
  (check-equal? "shop" (why-not (cons '("sslmode" . "require") (database-test/server:settings "shop"))))
  (putenv "PGHOSTADDR" "127.0.0.1")
  (check-equal? "shop" (why-not (database-test/server:settings "shop")))
  (check-equal? '() (tunnels)))

(test "through ssh .pgpass is asked for the host, port, database and user of the definition, and only where it says so"
  (let ([l (database-test/listener:listen!)])
    (write-file! (home ".pgpass") (format "*:~a:else:app:another database's" (database-test/listener:listener-port l)) (format "127.0.0.1:~a:shop:app:with\\:colon" (database-test/listener:listener-port l)) "*:*:*:*:anyone's")
    (chmod (home ".pgpass") #o600)
    (putenv "PGPASSWORD" "the environment's")
    (for-each
      (lambda (password settings expected)
        (database-test/listener:forget! l)
        (options:set! ask:password-reader (lambda (question) (error 'tunnels "asked")))
        (let ([c (database/connections:open
                   (database/definitions:make "looked up" 'postgres (append settings (list (cons "port" (number->string (database-test/listener:listener-port l))) (cons "user" "app"))) '(ssh "bastion") #f password))])
          (guard (x [#t (void)]) (ended (database/connections:rows c)))
          (close! c)
          (check-equal? (list password settings expected) (list password settings (map cadr (database-test/listener:listener-got l))))))
      '(file ask kept file file)
      '((("host" . "127.0.0.1") ("dbname" . "shop")) (("host" . "127.0.0.1") ("dbname" . "shop")) (("host" . "127.0.0.1") ("dbname" . "shop")) (("host" . "127.0.0.1") ("dbname" . "else")) (("host" . "localhost") ("dbname" . "shop")))
      '(("with:colon") () () ("another database's") ("anyone's")))
    (database-test/listener:close! l)))
