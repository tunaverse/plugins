#!tuna
(import (tuna) (test) (test-runner) (calendar caldav) (calendar accounts) (calendar-test server) (calendar-test feed)
        (processes) (libcurl) (only (base64) bytevector->base64))

(unless (processes:program-path "python3") (test-runner:skip-file "python3 not installed"))

(define server (calendar-test/server:start!))
(define user "robin")
(define password "correct-horse-battery")

(define (url path) (calendar-test/server:url server path))
(define (session) (calendar/accounts:session (list (calendar-test/server:host server)) user password))

(define (kind-of thunk)
  "Returns the kind of failure THUNK raises, or what it returns."
  (guard (c [(calendar/caldav:failure? c) (calendar/caldav:failure-kind c)])
    (thunk)))

(define (words-of thunk)
  (guard (c [(calendar/caldav:failure? c)
             (string-append (condition-message c) " " (format "~s" (calendar/caldav:failure-detail c)))])
    (thunk)
    ""))

(define (discover s) (calendar/caldav:discover s (url "/")))

(define (fresh!)
  (calendar-test/server:reset! server)
  (calendar-test/server:calendar! server "work" "name=Work" "color=%23FF3B30FF" "shared=1")
  (calendar-test/server:calendar! server "team" "name=Team" "writable=0")
  (calendar-test/server:event! server "work" "a.ics"
    (calendar-test/feed:event "a" "Lunch" "20270310T120000Z" "20270310T130000Z"))
  (calendar-test/server:clear-log! server))

(define (sent) (calendar-test/server:requests server))

(define (contains? text part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length text))
         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(test "discovery finds the calendars with their names, colours, privileges and sharing"
  (fresh!)
  (let-values ([(home addresses calendars) (discover (session))])
    (check-equal? (url "/dav/calendars/robin/") home)
    (check-equal? '("robin@home.example") addresses)
    (check-equal? '("Work" "Team") (map calendar/caldav:calendar-name calendars))
    (check-equal? '("#FF3B30FF" #f) (map calendar/caldav:calendar-color calendars))
    (check-equal? '(#t #f) (map calendar/caldav:calendar-writable? calendars))
    (check-equal? '(#t #f) (map calendar/caldav:calendar-shared? calendars))
    (check-equal? '(#t #t) (map calendar/caldav:calendar-sync? calendars))))

(test "the password is sent only once the server has asked for it"
  (fresh!)
  (discover (session))
  (check-equal? "none" (let ([line (car (sent))]) (substring line (- (string-length line) 4) (string-length line)))))

(test "the session refuses every method but those that read, and none reaches the server"
  (fresh!)
  (let ([s (session)])
    (for-each (lambda (method)
                (check-equal? 'method
                  (kind-of (lambda () (calendar/caldav:send-request s method (url "/dav/calendars/robin/work/a.ics") '() #f)))))
      '("PUT" "DELETE" "POST" "PROPPATCH" "MKCALENDAR" "MKCOL" "MOVE" "COPY" "LOCK" "UNLOCK" "ACL" "PATCH" "put" "Delete")))
  (check-equal? '() (sent)))

(test "every request the plugin can make reads"
  (fresh!)
  (calendar-test/server:mode! server "multiget-forgets" "1")
  (let ([s (session)])
    (let-values ([(home addresses calendars) (discover s)])
      (let ([work (calendar/caldav:calendar-url (car calendars))])
        (let*-values ([(members folder) (calendar/caldav:list-members s work)]
                      [(token) (calendar/caldav:collection-token s work)])
          (calendar/caldav:count-events s work)
          (calendar/caldav:sync-changes s work "")
          (calendar/caldav:sync-changes s work token)
          (calendar/caldav:multiget s work (map cadr members))
          (calendar/caldav:fetch s work (cadr (car members)))))))
  (let ([methods (calendar-test/server:methods server)])
    (check (< 8 (length methods)))
    (check (for-all (lambda (m) (member m '("PROPFIND" "REPORT" "GET"))) methods))))

(test "members are the resources of the calendar's own folder, by name"
  (fresh!)
  (calendar-test/server:event! server "work" "with%20space%40x.ics"
    (calendar-test/feed:event "b" "Spaced" "20270311T120000Z" "20270311T130000Z"))
  (let ([s (session)])
    (let-values ([(home addresses calendars) (discover s)])
      (let ([work (calendar/caldav:calendar-url (car calendars))])
        (let-values ([(members folder) (calendar/caldav:list-members s work)])
          (check-equal? '("a.ics" "with space@x.ics") (map car members))
          (let ([got (calendar/caldav:multiget s work (map cadr members))])
            (check-equal? '("a.ics" "with space@x.ics") (map car got))
            (check (contains? (utf8->string (caddr (cadr got))) "SUMMARY:Spaced\n"))))))))

(test "a redirect to a host not allowed is not followed, and no request reaches it"
  (fresh!)
  (let ([other (format "http://localhost:~a/dav/" (let ([h (calendar-test/server:host server)])
                                                     (substring h 10 (string-length h))))])
    (calendar-test/server:mode! server "at PROPFIND /dav/" (string-append "redirect " other))
    (check-equal? 'host (kind-of (lambda () (discover (session)))))
    (check (not (exists (lambda (line) (contains? line " localhost:")) (sent))))))

(test "a server's own addresses are held to the same hosts"
  (fresh!)
  (calendar-test/server:mode! server "at PROPFIND /dav/principals/" "redirect https://elsewhere.example/p/")
  (check-equal? 'host (kind-of (lambda () (discover (session)))))
  (check-equal? "\"elsewhere.example\""
    (let ([s (words-of (lambda () (discover (session))))])
      (substring s (- (string-length s) 19) (string-length s)))))

(test "plain HTTP goes to this computer alone"
  (check-equal? #f (calendar/caldav:server-url "http://cal.example/"))
  (check-equal? #f (calendar/caldav:server-url "https://robin:secret@cal.example/"))
  (check-equal? "https://cal.example/dav" (calendar/caldav:server-url "cal.example/dav"))
  (check (not (calendar/caldav:allows? '("cal.example") "http://cal.example/")))
  (check (calendar/caldav:allows? '("cal.example") "https://cal.example/a"))
  (check (not (calendar/caldav:allows? '("cal.example") "https://cal.example:444/a")))
  (check (calendar/caldav:allows? '("*.icloud.com") "https://p42-caldav.icloud.com/a"))
  (check (not (calendar/caldav:allows? '("*.icloud.com") "https://icloud.com.evil.example/a")))
  (check (not (calendar/caldav:allows? '("*.icloud.com") "https://evilicloud.com/a")))
  (check (not (calendar/caldav:allows? '("cal.example") "https://cal.example.evil.example/a"))))

(define (run! program . arguments)
  (let-values ([(status output errors) (processes:run program arguments #f (processes:options [separate-stderr #t]))])
    (unless (eqv? status 0) (error 'caldav-test (utf8->string errors)))))

(define (certificate! name subject)
  (let ([config (string-append name ".cnf")])
    (call-with-output-file config
      (lambda (port)
        (put-string port (string-append "[req]\ndistinguished_name = dn\nx509_extensions = v3\nprompt = no\n[dn]\nCN = test\n"
                                        "[v3]\nbasicConstraints = critical,CA:true\nsubjectAltName = " subject "\n"))))
    (run! "openssl" "req" "-x509" "-newkey" "rsa:2048" "-nodes" "-days" "2" "-config" config
      "-keyout" (string-append name ".key") "-out" (string-append name ".pem"))))

(when (processes:program-path "openssl")
  (certificate! "right" "IP:127.0.0.1")
  (certificate! "wrong" "DNS:other.example"))

(define (tls-session certificate port-host)
  (let ([header (string-append "Basic " (bytevector->base64 (string->utf8 (string-append user ":" password))))])
    (calendar/caldav:make-session (list port-host) (lambda (refused?) (and (not refused?) header)) certificate 20 1000000)))

(define (run-tls! certificate thunk)
  (let ([tls (calendar-test/server:start! (string-append certificate ".pem") (string-append certificate ".key"))])
    (dynamic-wind void (lambda () (thunk tls)) (lambda () (calendar-test/server:stop! tls)))))

(if (processes:program-path "openssl")
    (begin
      (test "a server whose certificate names another host, as a name server that lies would reach, is not given the password"
        (run-tls! "wrong"
          (lambda (tls)
            (let ([s (tls-session "wrong.pem" (calendar-test/server:host tls))])
              (check-equal? 'certificate
                (kind-of (lambda () (calendar/caldav:discover s (calendar-test/server:url tls "/")))))))))
      (test "never from HTTPS to HTTP, even to this computer"
        (run-tls! "right"
          (lambda (tls)
            (fresh!)
            (calendar-test/server:mode! tls "at PROPFIND /" (string-append "redirect " (url "/dav/")))
            (let ([header (string-append "Basic " (bytevector->base64 (string->utf8 (string-append user ":" password))))])
              (let ([s (calendar/caldav:make-session (list (calendar-test/server:host tls) (calendar-test/server:host server))
                         (lambda (refused?) (and (not refused?) header)) "right.pem" 20 1000000)])
                (check-equal? 'insecure
                  (kind-of (lambda () (calendar/caldav:discover s (calendar-test/server:url tls "/")))))
                (check-equal? '() (sent))))))))
    (test-runner:skip-test "a server whose certificate names another host is not given the password" "no openssl"))

(define (fault! spec)
  (fresh!)
  (calendar-test/server:mode! server "at PROPFIND /dav/" spec))

(define (small-session seconds)
  (let ([header (string-append "Basic " (bytevector->base64 (string->utf8 (string-append user ":" password))))])
    (calendar/caldav:make-session (list (calendar-test/server:host server))
      (lambda (refused?) (and (not refused?) header)) #f seconds (* 64 1024 1024))))

(test "an answer of 100 MB is refused"
  (fault! "huge")
  (check-equal? 'too-large (kind-of (lambda () (discover (session))))))

(test "an answer that never ends is given up, fast or slow"
  (fault! "endless")
  (check-equal? 'too-large (kind-of (lambda () (discover (session)))))
  (fault! "endless 0.2")
  (check-equal? 'slow (kind-of (lambda () (discover (small-session 1))))))

(test "XML that is damaged, or declares a document type, is refused"
  (for-each (lambda (body)
              (fault! (string-append "body " body))
              (check-equal? 'damaged (kind-of (lambda () (discover (session))))))
    '("<?xml version=\"1.0\"?><d:multistatus xmlns:d=\"DAV:\"><d:resp"
      "<!DOCTYPE m [<!ENTITY a \"aaaaaaaaaa\">]><d:multistatus xmlns:d=\"DAV:\">&a;</d:multistatus>"
      "<html>sign in</html>"))
  (fresh!)
  (calendar-test/server:mode! server "at PROPFIND /" "body <html>no calendars here</html>")
  (check-equal? 'not-caldav (kind-of (lambda () (discover (session))))))

(test "a refused password says so, naming the host alone"
  (fresh!)
  (calendar-test/server:password! server "another")
  (check-equal? 'unauthorized (kind-of (lambda () (discover (session))))))

(test "a server that asks to wait says how long"
  (fault! "status 429")
  (check-equal? "the server asks to wait (120 seconds)"
    (guard (c [(calendar/caldav:failure? c) (calendar/caldav:failure-text c)]) (discover (session)))))

(test "a server that cannot be reached is offline, its address the only word of it"
  (check-equal? 'offline
    (kind-of (lambda () (calendar/caldav:discover (calendar/accounts:session '("127.0.0.1:1") user password) "http://127.0.0.1:1/")))))

(test "a host that holds the password is neither asked about nor named"
  (fresh!)
  (calendar-test/server:mode! server "at PROPFIND /dav/principals/"
    (string-append "redirect https://" password ".elsewhere.example/"))
  (check-equal? 'host (kind-of (lambda () (discover (session)))))
  (check-equal? #f (guard (c [(calendar/caldav:failure? c) (calendar/caldav:failure-detail c)]) (discover (session)))))

(test "a calendar's events are counted without its tasks"
  (fresh!)
  (calendar-test/server:event! server "work" "t.ics"
    "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//T//EN\r\nBEGIN:VTODO\r\nUID:t\r\nSUMMARY:Task\r\nEND:VTODO\r\nEND:VCALENDAR\r\n")
  (let ([s (session)])
    (let-values ([(home addresses calendars) (discover s)])
      (check-equal? 1 (calendar/caldav:count-events s (calendar/caldav:calendar-url (car calendars)))))))
