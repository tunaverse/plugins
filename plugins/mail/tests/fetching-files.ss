#!tuna
(import (tuna) (test) (test-runner) (processes) (mail servers) (mail-test maildir))

(mail-test/maildir:require-programs! '("openssl" "python3"))

(define lines '())

(mail-test/maildir:write-file! (mail-test/maildir:home "openssl.cnf")
  "[req]\ndistinguished_name = dn\nx509_extensions = v3\nprompt = no\n[dn]\nCN = localhost\n[v3]\nbasicConstraints = critical,CA:true\nsubjectAltName = DNS:localhost\n")
(mail-test/maildir:run! "openssl" "req" "-x509" "-newkey" "rsa:2048" "-nodes" "-days" "2" "-config" (mail-test/maildir:home "openssl.cnf")
  "-keyout" (mail-test/maildir:home "key.pem") "-out" (mail-test/maildir:home "cert.pem"))

(define server
  (processes:start "python3"
    (list (string-append (path-parent (module-file '(mail-test maildir))) "/files.py") (mail-test/maildir:home "cert.pem") (mail-test/maildir:home "key.pem"))
    (processes:line-receiver (lambda (line end) (unless (eof-object? line) (set! lines (append lines (list line))))))
    (lambda (status) (void)) (processes:options [query-on-exit #f] [separate-stderr #t])))

(test-runner:wait-until (lambda () (pair? lines)) (lambda () (processes:error-output server)))

(define (fetch path certificates)
  (let-values ([(text status)
                (suspend
                  (lambda (resume)
                    (fork-task
                      (lambda (restore)
                        (let-values ([(text status) (fetch-configuration (format "https://localhost:~a~a" (car lines) path) certificates)])
                          (resume (lambda () (values text status))))))))])
    (list (if (and text (fx> (string-length text) 20)) (string-length text) text) status)))

(define own (mail-test/maildir:home "cert.pem"))

(test "a file is fetched over HTTPS; one that is not there, is too long, unpacks to more or is elsewhere is none"
  (check-equal? '(("<clientConfig/>" 200) (#f 404) (#f 302) (100000 200) (#f 200) (#f 200))
    (map (lambda (path) (fetch path own)) '("/ok" "/none" "/moved" "/most" "/more" "/packed"))))

(test "a server whose certificate is not trusted, or that is not there, has not answered"
  (check-equal? '(#f #f) (fetch "/ok" #f))
  (set! lines (cons "1" (cdr lines)))
  (check-equal? '(#f #f) (fetch "/ok" own)))

(test "a request says nothing but where it goes and what it takes"
  (check
    (for-all
      (lambda (line)
        (for-all
          (lambda (part) (exists (lambda (name) (mail-test/maildir:starts-with? part name)) '("/" "host=" "accept=" "accept-encoding=" "deflate" "gzip" "br" "zstd")))
          (filter (lambda (part) (not (string=? part "")))
            (let split ([chars (string->list line)] [part '()] [parts '()])
              (define (with-part) (cons (list->string (reverse part)) parts))
              (cond [(null? chars) (with-part)] [(char=? (car chars) #\space) (split (cdr chars) '() (with-part))] [else (split (cdr chars) (cons (car chars) part) parts)])))))
      (cdr lines)))
  (check-equal? 6 (length (cdr lines))))

(processes:stop! server)
