#!tuna
(plugin (mail-test server))
(import (processes) (test-runner) (mail-test maildir))

(define %folder #f)
(define %process #f)
(define %ended #f)
(define %output '())
(define %port #f)

(define (folder . parts) (apply string-append %folder (map (lambda (p) (string-append "/" p)) parts)))

(define (port) %port)

(define (%text program . arguments)
  (let ([text (apply mail-test/maildir:run! program arguments)])
    (let ([n (string-length text)])
      (if (and (fx> n 0) (char=? (string-ref text (fx- n 1)) #\newline)) (substring text 0 (fx- n 1)) text))))

(define (%starts-with? s prefix)
  (and (fx>= (string-length s) (string-length prefix)) (string=? (substring s 0 (string-length prefix)) prefix)))

(define (%contains? s part)
  (let ([n (string-length s)] [m (string-length part)])
    (let loop ([i 0]) (cond [(fx> (fx+ i m) n) #f] [(string=? (substring s i (fx+ i m)) part) #t] [else (loop (fx+ i 1))]))))

(define (%read-text path)
  (if (file-exists? path) (utf8->string (mail-test/maildir:read-file path)) ""))

;; dovecot 2.4 refuses 2.3's settings and 2.3 refuses 2.4's, and Ubuntu
;; 24.04 ships 2.3 while Homebrew ships 2.4.
(define (%configuration version port user group options)
  (let ([common
         (lambda (lines) (apply string-append (map (lambda (l) (string-append l "\n")) lines)))]
        [mailboxes
         (string-append
           (if (memq 'labels options)
               (if (%starts-with? version "2.3") "imap_capability = +X-GM-EXT-1\n" "imap_capability {\n  X-GM-EXT-1 = yes\n}\n")
               "")
           "namespace inbox {\n  inbox = yes\n"
           (if (memq 'inside-inbox options) "  separator = .\n  prefix = INBOX.\n" "  separator = /\n")
           (if (memq 'labels options)
               "  mailbox \"[Mail]/All\" {\n    special_use = \\All\n    auto = create\n  }\n  mailbox Label {\n    auto = create\n  }\n"
               "")
           (if (memq 'no-archive options) "" "  mailbox Archive {\n    special_use = \\Archive\n    auto = create\n  }\n")
           "  mailbox Drafts {\n    special_use = \\Drafts\n    auto = create\n  }\n  mailbox Sent {\n    special_use = \\Sent\n    auto = create\n  }\n  mailbox Trash {\n    special_use = \\Trash\n    auto = create\n  }\n  mailbox Junk {\n    special_use = \\Junk\n    auto = create\n  }\n}\n")]
        [services
         (format "service imap-login {\n  chroot =\n  inet_listener imap {\n    port = 0\n  }\n  inet_listener imaps {\n    port = ~a\n  }\n}\nservice anvil {\n  chroot =\n}\n" port)])
    (if (%starts-with? version "2.3")
        (string-append
          (common
            (list (format "base_dir = ~a" (folder "run")) (format "state_dir = ~a" (folder "state"))
                  (format "log_path = ~a" (folder "dovecot.log")) (format "default_internal_user = ~a" user)
                  (format "default_internal_group = ~a" group) (format "default_login_user = ~a" user) "protocols = imap"
                  "listen = 127.0.0.1" "auth_mechanisms = plain login" "ssl = required"
                  (format "ssl_cert = <~a" (folder "cert.pem")) (format "ssl_key = <~a" (folder "key.pem"))
                  (format "mail_location = maildir:~a/%u:INBOX=~a/%u" (folder "mail") (folder "mail"))
                  (format "mail_uid = ~a" user) (format "mail_gid = ~a" group) "first_valid_uid = 0"
                  (format "passdb {\n  driver = passwd-file\n  args = ~a\n}" (folder "users"))
                  (format "userdb {\n  driver = static\n  args = uid=~a gid=~a home=~a/%u\n}" user group (folder "home"))))
          services mailboxes)
        (string-append
          (common
            (list "dovecot_config_version = 2.4.0" "dovecot_storage_version = 2.4.0" (format "default_vsz_limit = ~a" (%data-limit))
                  (format "base_dir = ~a" (folder "run")) (format "state_dir = ~a" (folder "state"))
                  (format "log_path = ~a" (folder "dovecot.log")) (format "default_internal_user = ~a" user)
                  (format "default_internal_group = ~a" group) (format "default_login_user = ~a" user) "protocols = imap"
                  "listen = 127.0.0.1" "auth_mechanisms = plain login" "ssl = required"
                  (format "ssl_server_cert_file = ~a" (folder "cert.pem")) (format "ssl_server_key_file = ~a" (folder "key.pem"))
                  "mail_driver = maildir" (format "mail_path = ~a/%{user}" (folder "mail"))
                  (format "mail_inbox_path = ~a/%{user}" (folder "mail"))
                  (format "mail_uid = ~a" user) (format "mail_gid = ~a" group) "first_valid_uid = 0"
                  (format "passdb passwd-file {\n  passwd_file_path = ~a\n}" (folder "users"))
                  (format "userdb static {\n  fields {\n    uid = ~a\n    gid = ~a\n    home = ~a/%{user}\n  }\n}" user group (folder "home"))))
          services mailboxes))))

;; Seen on GitHub's macOS runners with Homebrew's dovecot 2.4: the login
;; and PassCmd work, then the session ends with "Connection closed (No
;; commands sent)" and mbsync reads an unexpected EOF.
(define (require-sessions!)
  (when (string=? (%text "uname" "-s") "Darwin")
    (test-runner:skip-file
      "dovecot run as a user ends each session after login on macOS (\"Connection closed (No commands sent)\"); real mbsync against a server is tested on Linux")))

;; dovecot sets each service's data limit to its vsz_limit, ending the
;; service when setrlimit refuses. Its unlimited is 2^64-1, past macOS's
;; own infinity of 2^63-1, which macOS refuses to a user, and macOS also
;; refused its 256M default; macOS's infinity it takes.
(define (%data-limit)
  (if (string=? (%text "uname" "-s") "Darwin") "9223372036854775807" "unlimited"))

;; The certificate names 127.0.0.1, which mbsync connects to and checks.
(define (%make-certificate!)
  (mail-test/maildir:write-file! (folder "openssl.cnf")
    "[req]\ndistinguished_name = dn\nx509_extensions = v3\nprompt = no\n[dn]\nCN = 127.0.0.1\n[v3]\nbasicConstraints = critical,CA:true\nsubjectAltName = IP:127.0.0.1,DNS:imap.localhost\n")
  (mail-test/maildir:run! "openssl" "req" "-x509" "-newkey" "rsa:2048" "-nodes" "-days" "2" "-config" (folder "openssl.cnf")
    "-keyout" (folder "key.pem") "-out" (folder "cert.pem")))

;; A port another program holds makes dovecot end with "Address already
;; in use", so the next is tried.
;; Options are of inside-inbox, whose folders all start INBOX., no-archive,
;; and labels, which announces copies under labels and names a folder of all.
(define (start! users . options)
  (set! %folder (%text "mktemp" "-d" "/tmp/tuna-mail-XXXXXX"))
  (for-each (lambda (f) (mail-test/maildir:run! "mkdir" "-p" (folder f))) '("run" "state" "home" "mail"))
  (%make-certificate!)
  (mail-test/maildir:write-file! (folder "users")
    (apply string-append (map (lambda (u) (format "~a:{PLAIN}~a::::::\n" (car u) (cdr u))) users)))
  (random-seed (fx+ 1 (fxmodulo (time-nanosecond (current-time)) 1000000)))
  (let ([version (%text "dovecot" "--version")] [user (%text "id" "-un")] [group (%text "id" "-gn")])
    (let try ([port (fx+ 20000 (random 30000))] [tries 0])
      (when (fx= tries 20) (error 'mail-test/server:start! "no port found for dovecot"))
      (mail-test/maildir:write-file! (folder "dovecot.conf") (%configuration version port user group options))
      (let* ([ended #f]
             [p (processes:start "dovecot" (list "-F" "-c" (folder "dovecot.conf"))
                  (lambda (bytes end) (unless (eof-object? bytes) (set! %output (cons (utf8->string (bytevector-copy bytes)) %output))))
                  (lambda (status) (set! ended status)) (processes:options [query-on-exit #f]))])
        (test-runner:wait-until
          (lambda () (or ended (%contains? (%read-text (folder "dovecot.log")) "starting up")))
          (lambda () (%read-text (folder "dovecot.log"))))
        (if ended
            (if (%contains? (%read-text (folder "dovecot.log")) "in use")
                (try (fx+ 20000 (random 30000)) (fx+ tries 1))
                (error 'mail-test/server:start! "dovecot ended" (%read-text (folder "dovecot.log"))))
            (begin (set! %process p) (set! %port port) (set! %ended (lambda () ended))))))))

;; dovecot reads SIGHUP as a reload, so it is ended with SIGTERM.
(define (stop!)
  (when %process
    (processes:signal! %process (processes:signal term))
    (test-runner:wait-until %ended)
    (set! %process #f))
  (when %folder
    (mail-test/maildir:run! "rm" "-rf" %folder)
    (set! %folder #f)))

(define %delivered 0)

(define (%deliver-into! box text)
  (set! %delivered (fx+ %delivered 1))
  (for-each (lambda (sub) (mail-test/maildir:run! "mkdir" "-p" (string-append box "/" sub))) '("cur" "new" "tmp"))
  (mail-test/maildir:write-file! (format "~a/new/1796400~3,'0d.~a.server" box %delivered %delivered) text))

(define (deliver! user text) (%deliver-into! (folder "mail" user) text))

(define (deliver-to! user name text) (%deliver-into! (%folder-path user name) text))

;; isync 1.4 spells TLSType as SSLType.
(define (%tls-keyword)
  (if (%starts-with? (%text "mbsync" "--version") "isync 1.4") "SSLType" "TLSType"))

(define (certificate) (folder "cert.pem"))

(define (tls-lines) (format "~a IMAPS\nCertificateFile ~a" (%tls-keyword) (folder "cert.pem")))

;; dovecot's Maildir++ layout: every folder is beside the inbox, a dot
;; first and a dot for each /.
(define (%folder-path user name)
  (folder "mail" user (string-append "." (list->string (map (lambda (c) (if (char=? c #\/) #\. c)) (string->list name))))))

(define (make-folder! user name)
  (for-each (lambda (sub) (mail-test/maildir:run! "mkdir" "-p" (string-append (%folder-path user name) "/" sub))) '("cur" "new" "tmp")))

(define (delete-folder! user name) (mail-test/maildir:run! "rm" "-r" (%folder-path user name)))

(define (folders-of user)
  (list-sort string<?
    (cons "INBOX"
      (map (lambda (name) (list->string (map (lambda (c) (if (char=? c #\.) #\/ c)) (cdr (string->list name)))))
           (filter (lambda (name)
                     (and (char=? (string-ref name 0) #\.) (file-directory? (folder "mail" user name "cur"))))
                   (directory-list (folder "mail" user)))))))

(define (%message-files user)
  (mail-test/maildir:split-lines
    (mail-test/maildir:run! "find" (folder "mail" user) "-path" "*/cur/*" "-o" "-path" "*/new/*")))

;; The flag a stands for a keyword dovecot sets itself.
(define (messages user)
  (list-sort string<?
    (map (lambda (path) (list->string (remv #\a (string->list (path-last path))))) (%message-files user))))

(define (%files-of user id)
  (filter (lambda (path) (%contains? (%read-text path) (string-append "<" id ">"))) (%message-files user)))

(define (folders-holding user id)
  (let ([root (string-append (folder "mail" user) "/")])
    (list-sort string<?
      (map (lambda (path)
             (let ([name (path-parent (path-parent path))])
               (if (fx< (string-length name) (string-length root)) "INBOX" (substring name (fx+ (string-length root) 1) (string-length name)))))
           (%files-of user id)))))

(define (mark-deleted! user id)
  (let ([path (car (%files-of user id))])
    (rename-file path (string-append path (if (%contains? path ":2,") "T" ":2,T")))))

(define (write-mbsyncrc! channels . options)
  (let ([tls (let ([o (assq 'tls-keyword options)]) (if o (cdr o) (%tls-keyword)))]
        [port (let ([o (assq 'port options)]) (if o (cdr o) %port))]
        [home (let ([o (assq 'home options)]) (if o (cdr o) (getenv "HOME")))])
    (mail-test/maildir:write-file! (string-append home "/.mbsyncrc")
      (apply string-append
        (map (lambda (c)
               (let ([name (car c)] [user (cadr c)] [pass (caddr c)])
                 (mail-test/maildir:run! "mkdir" "-p" (string-append home "/Mail/" name))
                 (string-append
                   (format "IMAPAccount ~a\nHost 127.0.0.1\nPort ~a\nUser ~a\n" name port user)
                   (if pass (format "PassCmd ~s\n" pass) "")
                   (format "~a IMAPS\nCertificateFile ~a\n\n" tls (folder "cert.pem"))
                   (format "IMAPStore ~a-remote\nAccount ~a\n\n" name name)
                   (format "MaildirStore ~a-local\nPath ~a/\nInbox ~a/INBOX\nSubFolders Verbatim\n\n"
                           name (string-append home "/Mail/" name) (string-append home "/Mail/" name))
                   (format "Channel ~a\nFar :~a-remote:\nNear :~a-local:\nPatterns *\nCreate Both\nExpunge Both\nCopyArrivalDate yes\nSyncState *\n\n"
                           name name name))))
             channels)))))

(define (log-text) (string-append (%read-text (folder "dovecot.log")) (apply string-append (reverse %output))))
