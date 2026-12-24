#!tuna
(plugin (mail-test sending))
(import (processes) (hooks) (test-runner) (mail send) (mail-test maildir))

(define-record-type (%server %make-server server?)
  (sealed #t)
  (fields folder process port))

(define (port server) (%server-port server))

(define (%script) (string-append (path-parent (module-file '(mail-test sending))) "/smtp.py"))

(define (start! name . modes) (%start! name '() modes))

;; The server speaks TLS from the connection on, as SMTPS does, with a
;; certificate for 127.0.0.1 that only a client given it trusts.
(define (start-tls! name . modes) (%start-certified! "--tls" name modes))

;; As at port 587: the client asks for TLS once it is connected.
(define (start-starttls! name . modes) (%start-certified! "--starttls" name modes))

(define (%start-certified! option name modes)
  (let ([folder (mail-test/maildir:home "smtp-certificate")])
    (unless (file-exists? (string-append folder "/cert.pem"))
      (mail-test/maildir:write-file! (string-append folder "/openssl.cnf")
        "[req]\ndistinguished_name = dn\nx509_extensions = v3\nprompt = no\n[dn]\nCN = 127.0.0.1\n[v3]\nbasicConstraints = critical,CA:true\nsubjectAltName = IP:127.0.0.1,DNS:smtp.localhost\n")
      (mail-test/maildir:run! "openssl" "req" "-x509" "-newkey" "rsa:2048" "-nodes" "-days" "2"
        "-config" (string-append folder "/openssl.cnf")
        "-keyout" (string-append folder "/key.pem") "-out" (string-append folder "/cert.pem")))
    (%start! name (list option (string-append folder "/cert.pem") (string-append folder "/key.pem")) modes)))

(define (certificate) (mail-test/maildir:home "smtp-certificate" "cert.pem"))

(define (%start! name options modes)
  (let ([folder (mail-test/maildir:home (string-append "smtp-" name))] [port #f])
    (mail-test/maildir:run! "rm" "-rf" folder)
    (mail-test/maildir:run! "mkdir" "-p" folder)
    (let* ([process (processes:start "python3" (append (list (%script)) options (list folder) modes)
                      (processes:line-receiver (lambda (line end) (unless port (set! port (string->number line)))))
                      (lambda (status) (void))
                      (processes:options [query-on-exit #f] [separate-stderr #t]))])
      (test-runner:wait-until (lambda () (or port (processes:status process)))
        (lambda () (processes:error-output process)))
      (unless port (error 'mail-test/sending:start! "the SMTP server did not start" (processes:error-output process)))
      (%make-server folder process port))))

(define (stop! server) (processes:stop! (%server-process server)))

(define (%session-file server n extension) (format "~a/session-~a.~a" (%server-folder server) n extension))

;; A session is counted from its start, which comes before the client can
;; have had an answer, so a program that has ended is counted.
(define (sessions server)
  (length (filter (lambda (name) (let ([n (string-length name)]) (and (fx> n 6) (string=? (substring name (fx- n 6) n) ".start"))))
                  (directory-list (%server-folder server)))))

(define (%wait-for-end! server n)
  (test-runner:wait-until (lambda () (file-exists? (%session-file server n "done")))))

;; A session in mode gate holds its reply to the message's end until
;; this opens the pipe it waits on.
(define (release! server n)
  (wait-until-held! server n)
  (mail-test/maildir:write-file! (%session-file server n "release") ""))

(define (wait-until-held! server n)
  (test-runner:wait-until (lambda () (file-exists? (%session-file server n "held")))))

(define (envelope server n)
  (%wait-for-end! server n)
  (mail-test/maildir:split-lines (utf8->string (mail-test/maildir:read-file (%session-file server n "envelope")))))

(define (data server n)
  (%wait-for-end! server n)
  (let ([file (%session-file server n "data")])
    (and (file-exists? file) (utf8->string (mail-test/maildir:read-file file)))))

;; The text of a message the client broke off is kept too; only one whose
;; end it sent is whole.
(define (whole? server n)
  (%wait-for-end! server n)
  (file-exists? (%session-file server n "whole")))

;; Larger than the client's socket buffers, so a server that stops
;; reading stops msmtp's writes.
(define (large-message id from to)
  (let* ([header (message id from to)]
         [line (string->utf8 (string-append (make-string 78 #\x) "\r\n"))]
         [count 200000]
         [n (bytevector-length line)]
         [bytes (make-bytevector (fx+ (bytevector-length header) (fx* n count)))])
    (bytevector-copy! header 0 bytes 0 (bytevector-length header))
    (do ([i 0 (fx+ i 1)]) ((fx= i count))
      (bytevector-copy! line 0 bytes (fx+ (bytevector-length header) (fx* i n)) n))
    bytes))

;; A file that holds a password must be the user's alone, or msmtp
;; refuses it.
(define write-msmtprc!
  (case-lambda
    [(accounts) (write-msmtprc! accounts (getenv "HOME"))]
    [(accounts home)
     (let ([path (string-append home "/.msmtprc")])
       (mail-test/maildir:write-file! path
         (apply string-append "defaults\ntls off\nauth off\n"
           (map (lambda (account)
                  (apply string-append
                    (format "\naccount ~a\nhost 127.0.0.1\nport ~a\nfrom ~a\n" (car account) (caddr account) (cadr account))
                    (map (lambda (line) (string-append line "\n")) (cdddr account))))
                accounts)))
       (mail-test/maildir:run! "chmod" "600" path))]))

(define (message id from to . more)
  (string->utf8
    (apply string-append
      (append
        (map (lambda (h) (string-append (car h) ": " (cdr h) "\r\n"))
             (append (list (cons "From" from) (cons "To" to) (cons "Subject" (string-append "About " id))
                           (cons "Message-ID" (string-append "<" id ">")) (cons "Date" "Wed, 09 Dec 2026 10:00:00 +0000"))
                     more))
        (list "\r\n" "Text of " id ".\r\n")))))

(define %c-kill (begin (load-shared-object #f) (foreign-procedure "kill" (int int) int)))

(define (kill-tuna!) (%c-kill (get-process-id) 9))

(define (draft-path name) (string-append mail/send:drafts-folder "/" name))

(define (make-draft! name)
  (let ([draft (draft-path name)])
    (mail-test/maildir:write-file! (string-append draft "/draft.tunamail") (string-append "Subject: " name "\n\nText\n"))
    (mail-test/maildir:write-file! (string-append draft "/photo.png") "not a picture")
    draft))

;; What the outbox held when it last told of a change, which it does once
;; an item's state is written and said.
(define %unended '())

(define (%unended? item)
  (case (mail/send:item-state item)
    [(queued submitting) #t]
    [(accepted) (not (mail/send:item-error item))]
    [else #f]))

(define (%note!) (set! %unended (filter %unended? (mail/send:items))))

(define (outcome item)
  (test-runner:wait-until (lambda () (not (memq item %unended)))
    (lambda () (map (lambda (i) (list (mail/send:item-id i) (mail/send:item-state i) (mail/send:item-error i)))
                    (mail/send:items))))
  (mail/send:item-state item))

(%note!)
(hooks:add! mail/send:changed %note!)
