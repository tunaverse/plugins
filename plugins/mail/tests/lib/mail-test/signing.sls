#!tuna
(plugin (mail-test signing))
(import (processes) (test-runner) (mail servers) (mail-test maildir) (mail-test server) (mail-test sending))

(define password "pa ss\"w\\rd")

;; imap.localhost is this computer to every resolver, and a name written in
;; full as an account's server must be.
(define (receiving port) (make-server "imap.localhost" port 'tls 'whole))

(define sending
  (case-lambda
    [(server) (sending server 'tls)]
    [(server security) (make-server "smtp.localhost" (mail-test/sending:port server) security 'whole)]))

;; Programs whose TLS library is OpenSSL trust these certificates. The
;; second is the name nixpkgs gives its variable.
(define (trust! . files)
  (let ([bundle (mail-test/maildir:home "trusted.pem")])
    (mail-test/maildir:write-file! bundle (apply string-append (map (lambda (f) (utf8->string (mail-test/maildir:read-file f))) files)))
    (for-each (lambda (name) (putenv name bundle)) '("SSL_CERT_FILE" "NIX_SSL_CERT_FILE"))))

(define-record-type (%imap %make-imap imap?)
  (fields process port (mutable commands)))

(define (port imap) (%imap-port imap))

(define (commands imap) (reverse (%imap-commands imap)))

(define (start-imap! mode)
  (let ([imap #f] [port #f] [process #f])
    (set! process
      (processes:start "python3"
        (list (string-append (path-parent (module-file '(mail-test signing))) "/imap.py") (mail-test/server:certificate) (mail-test/server:folder "key.pem") mode)
        (processes:line-receiver
          (lambda (line end)
            (unless (eof-object? line)
              (if imap (%imap-commands-set! imap (cons line (%imap-commands imap))) (set! port (string->number line))))
            (when (and port process (not imap)) (set! imap (%make-imap process port '())))))
        (lambda (status) (void)) (processes:options [query-on-exit #f] [separate-stderr #t])))
    (test-runner:wait-until (lambda () (or port (processes:status process))) (lambda () (processes:error-output process)))
    (unless imap (set! imap (%make-imap process port '())))
    imap))

(define (stop-imap! imap) (processes:stop! (%imap-process imap)))
