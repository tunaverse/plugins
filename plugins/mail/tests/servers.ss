#!tuna
(import (tuna) (test) (test-runner) (mail servers))

(define (file-of . servers) (format "<clientConfig version=\"1.1\"><emailProvider id=\"x\">~{~a~}</emailProvider></clientConfig>" servers))

(define (server tag type host port socket user . ways)
  (format "<~a type=\"~a\"><hostname>~a</hostname><port>~a</port><socketType>~a</socketType><username>~a</username>~{<authentication>~a</authentication>~}</~a>"
    tag type host port socket user ways tag))

(define (receiving host port . more)
  (server "incomingServer" "imap" host port (if (pair? more) (car more) "SSL") "%EMAILADDRESS%" "password-cleartext"))

(define (sending host) (server "outgoingServer" "smtp" host 465 "SSL" "%EMAILADDRESS%" "password-cleartext"))

(define (shown s) (and s (list (server-host s) (server-port s) (server-security s) (server-user s))))

(define (read-it text) (let-values ([(password? in out) (read-configuration text)]) (list password? (shown in) (shown out))))

(define ok-out (sending "smtp.ok.example"))

(test "a file names the first servers with encryption, those that take a password first, and how the user name is made"
  (check-equal? '(#t ("imap.ok.example" 993 tls whole) ("smtp.ok.example" 465 tls whole))
    (read-it (file-of (server "incomingServer" "pop3" "pop.ok.example" 995 "SSL" "%EMAILADDRESS%" "password-cleartext")
                      (receiving "Imap.OK.example" 993) ok-out)))
  (check-equal? '(#t ("two.ok.example" 993 tls local-part) ("smtp.ok.example" 587 starttls whole))
    (read-it (file-of (server "incomingServer" "imap" "one.ok.example" 993 "SSL" "%EMAILADDRESS%" "OAuth2")
                      (server "incomingServer" "imap" "two.ok.example" 993 "SSL" "%EMAILLOCALPART%" "OAuth2" "password-encrypted")
                      (server "outgoingServer" "smtp" "smtp.ok.example" 587 "STARTTLS" "somebody" "plain"))))
  (check-equal? '(#f ("one.ok.example" 993 tls whole) ("smtp.ok.example" 465 tls whole))
    (read-it (file-of (server "incomingServer" "imap" "one.ok.example" 993 "SSL" "%EMAILADDRESS%" "OAuth2") ok-out))))

(test "a hostile file names no server"
  (for-each
    (lambda (text) (check-equal? '(#f #f #f) (read-it text)))
    (list
      (file-of (receiving "imap.ok.example\"\nPassCmd \"evil" 993) ok-out)
      (file-of (receiving "$(id).ok.example" 993) ok-out)
      (file-of (receiving "localhost" 993) ok-out)
      (file-of (receiving "127.0.0.1" 993) ok-out)
      (file-of (receiving "::1" 993) ok-out)
      (file-of (receiving "-oProxyCommand.example" 993) ok-out)
      (file-of (receiving "a..example" 993) ok-out)
      (file-of (receiving "imap.ok\x202E;.example" 993) ok-out)
      (file-of (receiving (make-string 300 #\a) 993) ok-out)
      (file-of (receiving "imap.ok.example" 0) ok-out)
      (file-of (receiving "imap.ok.example" 65536) ok-out)
      (file-of (receiving "imap.ok.example" "993;id") ok-out)
      (file-of (receiving "imap.ok.example" "#e1e99999999") ok-out)
      (file-of (receiving "imap.ok.example" 143 "plain") ok-out)
      (file-of (receiving "imap.ok.example" 143 "STARTTLS") ok-out)
      (file-of (receiving "imap.ok.example" 993))
      (string-append "<!DOCTYPE x [<!ENTITY a \"aaaaaaaaaa\"><!ENTITY b \"&a;&a;&a;\">]>" (file-of (receiving "&b;.ok.example" 993) ok-out))
      "<!doctype html><html><body><h1>Welcome</h1></body></html>"
      (apply string-append (map (lambda (i) "<a><div>") (iota 5000)))
      "")))

(test "a server is typed as a host, with a port or without; what is none is refused"
  (define (typed text sending?) (shown (typed-server text sending? 'whole)))
  (check-equal? '("imap.ok.example" 993 tls whole) (typed " Imap.ok.example " #f))
  (check-equal? '("smtp.ok.example" 465 tls whole) (typed "smtp.ok.example" #t))
  (check-equal? '("smtp.ok.example" 587 starttls whole) (typed "smtp.ok.example:587" #t))
  (check-equal? '("imap.ok.example" 587 tls whole) (typed "imap.ok.example:587" #f))
  (check-equal? '(#f #f #f #f #f #f) (map (lambda (t) (typed t #t)) '("" "smtp" "smtp.ok.example:" "smtp.ok.example:0" "smtp.ok.example:1:2" "smtp.ok.example/x"))))

(test "a server is signed in to with the whole address, what stands before the @, or a name of its own"
  (check-equal? '("robin@home.example" "robin" "r.vale")
    (map (lambda (user) (server-login (make-server "imap.ok.example" 993 'tls user) "robin@home.example")) '(whole local-part "r.vale")))
  (check-equal? '(#t #t #f #f #f #f #f) (map user-name? '("robin" "robin@home.example" "" "a:b" "a;b" "a b" "a\"b"))))

;;; DNS answers

(define (u16 n) (list (fxsra n 8) (fxand n 255)))

(define (name-bytes text)
  (if (string=? text ".")
      '(0)
      (let loop ([chars (string->list text)] [label '()] [bytes '()])
        (define (with-label) (append bytes (cons (length label) (map char->integer (reverse label)))))
        (cond
          [(null? chars) (append (with-label) '(0))]
          [(char=? (car chars) #\.) (loop (cdr chars) '() (with-label))]
          [else (loop (cdr chars) (cons (car chars) label) bytes)]))))

(define (record type data) (append '(#xc0 12) (u16 type) (u16 1) '(0 0 1 0) (u16 (length data)) data))

(define (answer . records)
  (u8-list->bytevector
    (append '(0 1 129 128) (u16 1) (u16 (length records)) '(0 0 0 0) (name-bytes "home.example") (u16 33) (u16 1) (apply append records))))

(define (srv priority port host) (record type-srv (append (u16 priority) '(0 1) (u16 port) (name-bytes host))))

(define (mx priority host) (record type-mx (append (u16 priority) (name-bytes host))))

(define real (answer (srv 20 993 "Second.example") (srv 10 993 "first.example") (mx 5 "mx.example")))

(test "a DNS answer's records of one type are read, the first wanted first"
  (check-equal? '((10 "first.example" 993) (20 "second.example" 993)) (read-dns-answer real type-srv))
  (check-equal? '((5 "mx.example")) (read-dns-answer real type-mx))
  (check-equal? '((0 "home.example" 25)) (read-dns-answer (answer (record type-srv (append '(0 0 0 0 0 25) '(#xc0 12)))) type-srv)))

(define (outcome thunk) (guard (c [(serious-condition? c) 'refused]) (thunk) 'read))

(test "a DNS answer that points in a circle, past its end, or to a name without end is refused"
  (for-each
    (lambda (bytes) (check-equal? 'refused (outcome (lambda () (read-dns-answer bytes type-srv)))))
    (list
      (answer (record type-srv (append '(0 0 0 0 0 25) (u16 (fx+ #xc000 (fx+ 12 14 4 12 6))))))
      (answer (record type-srv '(0 0 0 0 0 25 #xff #xff)))
      (answer (record type-srv (append '(0 0 0 0 0 25) (apply append (map (lambda (i) (cons 63 (make-list 63 97))) (iota 8))) '(0))))
      (answer (record type-srv (append '(0 0 0 0 0 25) '(100 97 97))))
      #vu8(0 1 2))))

(test "20,000 answers with bytes changed or cut off are read or refused, and none hangs"
  (random-seed 7)
  (check
    (let loop ([i 0])
      (or (fx= i 20000)
          (let ([changed (bytevector-copy real)])
            (do ([k (random 8) (fx- k 1)]) ((fx< k 0)) (bytevector-u8-set! changed (random (bytevector-length changed)) (random 256)))
            (let* ([n (if (fx= 0 (random 3)) (random (bytevector-length changed)) (bytevector-length changed))] [cut (make-bytevector n)])
              (bytevector-copy! changed 0 cut 0 n)
              (and (memq (outcome (lambda () (read-dns-answer cut type-srv))) '(read refused)) (loop (fx+ i 1)))))))))

(test "the names above a mail host leave out an ending that is nobody's"
  (check-equal? '("eu.mailhost.example" "mailhost.example") (names-above "mx1.eu.mailhost.example"))
  (check-equal? '("mailhost.co.uk") (names-above "mx.mailhost.co.uk"))
  (check-equal? '("mailhost.example") (names-above "mx.mailhost.example"))
  (check-equal? '() (names-above "example")))

;;; The lookup

(define asked '())
(define asked-mutex (make-mutex))
(define (note! what) (with-mutex asked-mutex (set! asked (cons what asked))))

(define (own domain) (format "https://autoconfig.~a/mail/config-v1.1.xml" domain))
(define (well-known domain) (format "https://~a/.well-known/autoconfig/mail/config-v1.1.xml" domain))
(define (listed domain) (format "https://autoconfig.thunderbird.net/v1.1/~a" domain))

;; files and records are pairs of what is asked and the answer, a procedure
;; for one that takes its time. A name not among them is answered with no.
(define (look-up domain files records)
  (set! asked '())
  (let ([answer-of (lambda (found) (if (procedure? found) (found) found))])
    (suspend
      (lambda (resume)
        (look-up-servers domain (lambda (found) (resume (lambda () found)))
          (lambda (url)
            (note! url)
            (let ([found (assoc url files)])
              (if found
                  (let ([said (answer-of (cdr found))]) (if (string? said) (values said 200) (values #f said)))
                  (values #f 404))))
          (lambda (name type)
            (note! name)
            (let ([found (assoc (cons name type) records)]) (if found (answer-of (cdr found)) '()))))))))

(define (told found)
  (if (finding? found)
      (list (server-host (finding-receiving found)) (server-host (finding-sending found)) (finding-takes-password? found) (finding-named-by found)
            (finding-provider found))
      (list 'nothing (nothing-found-offline? found) (nothing-found-mail-host found))))

(define (servers-at host) (file-of (receiving (string-append "imap." host) 993) (sending (string-append "smtp." host))))

(define (oauth-at host)
  (file-of (server "incomingServer" "imap" (string-append "imap." host) 993 "SSL" "%EMAILADDRESS%" "OAuth2")
           (server "outgoingServer" "smtp" (string-append "smtp." host) 465 "SSL" "%EMAILADDRESS%" "OAuth2")))

(define (srv-records domain host)
  (list (cons (cons (string-append "_imaps._tcp." domain) type-srv) (list (list 0 (string-append "imap." host) 993)))
        (cons (cons (string-append "_submission._tcp." domain) type-srv) (list (list 0 (string-append "smtp." host) 465)))))

(define (mail-host domain host) (list (cons (cons domain type-mx) (list (list 10 host)))))

(define never (lambda () (condition-wait (make-condition) (let ([m (make-mutex)]) (mutex-acquire m) m)) 404))

(test "the domain's own file wins over the list, and the list over DNS"
  (check-equal? '("imap.one.example" "smtp.one.example" #t domain #f)
    (told (look-up "home.example" (list (cons (own "home.example") (servers-at "one.example")) (cons (listed "home.example") (servers-at "two.example")))
            (srv-records "home.example" "three.example"))))
  (check-equal? '("imap.one.example" "smtp.one.example" #t domain #f)
    (told (look-up "home.example" (list (cons (well-known "home.example") (servers-at "one.example")) (cons (listed "home.example") (servers-at "two.example")))
            (srv-records "home.example" "three.example"))))
  (check-equal? '("imap.two.example" "smtp.two.example" #t list #f)
    (told (look-up "home.example" (list (cons (listed "home.example") (servers-at "two.example"))) (srv-records "home.example" "three.example"))))
  (check-equal? '("imap.three.example" "smtp.three.example" #t dns #f) (told (look-up "home.example" '() (srv-records "home.example" "three.example")))))

(test "a better source that has not answered is waited for, and a worse one is not"
  (check-equal? '("imap.one.example" "smtp.one.example" #t domain #f)
    (told (look-up "home.example"
            (list (cons (own "home.example") (lambda () (sleep (make-time 'time-duration 200000000 0)) (servers-at "one.example")))
                  (cons (listed "home.example") (servers-at "two.example")))
            '())))
  (let ([start (current-time 'time-monotonic)])
    (check-equal? '("imap.one.example" "smtp.one.example" #t domain #f)
      (told (look-up "home.example" (list (cons (own "home.example") (servers-at "one.example")) (cons (listed "home.example") never)) '())))
    (check (fx< (time-second (time-difference (current-time 'time-monotonic) start)) 4))))

(test "a file that takes a password wins over one that offers other ways alone, which is an answer all the same"
  (check-equal? '("imap.two.example" "smtp.two.example" #t list #f)
    (told (look-up "home.example" (list (cons (own "home.example") (oauth-at "one.example")) (cons (listed "home.example") (servers-at "two.example"))) '())))
  (check-equal? '("imap.one.example" "smtp.one.example" #f domain #f)
    (told (look-up "home.example" (list (cons (own "home.example") (oauth-at "one.example"))) (mail-host "home.example" "mx.mailhost.example")))))

(test "with no answer the names above the first mail host are asked, the longest and the shortest, and told as DNS's word"
  (check-equal? '("imap.mailhost.example" "smtp.mailhost.example" #t domain "mailhost.example")
    (told (look-up "home.example" (list (cons (own "mailhost.example") (servers-at "mailhost.example"))) (mail-host "home.example" "mx1.a.eu.mailhost.example"))))
  (check-equal? #f (member (own "eu.mailhost.example") asked))
  (check (member (own "a.eu.mailhost.example") asked)))

(test "a hostile mail host is not asked about"
  (check-equal? '(nothing #f #f) (told (look-up "home.example" '() (mail-host "home.example" "mx.evil/@x.example"))))
  (check-equal? '() (filter (lambda (what) (memv #\@ (string->list what))) asked)))

(test "hosts inside the address's own domain are its own to name; any other DNS names are not"
  (check-equal? '("imap.home.example" "smtp.home.example" #t domain #f) (told (look-up "home.example" '() (srv-records "home.example" "home.example"))))
  (check-equal? 'dns (finding-named-by (look-up "home.example" '() (srv-records "home.example" "nothome.example"))))
  (check-equal? 'dns (finding-named-by (look-up "home.example" '() (srv-records "home.example" "home.example.evil.example")))))

(test "in SRV records the port tells the encryption, and a service named . is none"
  (let ([found (look-up "home.example" '() (srv-records "home.example" "three.example"))])
    (check-equal? '("smtp.three.example" 465 tls whole) (shown (finding-sending found))))
  (check-equal? '(nothing #f #f)
    (told (look-up "home.example" '()
            (list (cons (cons "_imaps._tcp.home.example" type-srv) '((0 "." 0)))
                  (cons (cons "_submission._tcp.home.example" type-srv) '((0 "smtp.three.example" 587))))))))

(test "nothing found tells the mail host inside the domain, and no network when the list did not answer either"
  (check-equal? '(nothing #f "mx.home.example") (told (look-up "home.example" '() (mail-host "home.example" "mx.home.example"))))
  (check-equal? '(nothing #t #f) (told (look-up "home.example" (map (lambda (at) (cons (at "home.example") #f)) (list own well-known listed)) '()))))

(test "the two rounds end by themselves when nobody answers, within 10 seconds"
  (let* ([start (current-time 'time-monotonic)]
         [found (look-up "home.example"
                  (append (map (lambda (at) (cons (at "home.example") never)) (list own well-known listed))
                          (map (lambda (at) (cons (at "mailhost.example") never)) (list own well-known listed)))
                  (mail-host "home.example" "mx.mailhost.example"))])
    (check-equal? '(nothing #t #f) (told found))
    (check (fx<= 9 (time-second (time-difference (current-time 'time-monotonic) start)) 11))))

(test "the domain alone is sent"
  (look-up "home.example" '() '())
  (check-equal?
    (list-sort string<? (list "home.example" "_imaps._tcp.home.example" "_submissions._tcp.home.example" "_submission._tcp.home.example"
                              (own "home.example") (well-known "home.example") (listed "home.example")))
    (list-sort string<? asked)))
