#!tuna
(plugin (calendar-test server))
(import (processes) (test-runner) (libcurl))

(define (%script) (string-append (path-parent (module-file '(calendar-test server))) "/caldav.py"))

(define-record-type (%server %make-server server?)
  (sealed #t)
  (fields scheme process port client))

(define (start! . certificate)
  "Starts a CalDAV server of caldav.py, with TLS when given the paths of a certificate and its key."
  (let* ([port #f]
         [process (processes:start "python3" (cons (%script) certificate)
                    (processes:line-receiver (lambda (line end) (unless port (set! port (string->number line)))))
                    (lambda (status) (void))
                    (processes:options [query-on-exit #f] [separate-stderr #t]))])
    (test-runner:wait-until (lambda () (or port (processes:status process)))
      (lambda () (processes:error-output process)))
    (%make-server (if (null? certificate) "http" "https") process port
      (if (null? certificate) (make-http-client) (make-http-client (http-options [ca-file (car certificate)]))))))

(define (attach port)
  "Returns the server of caldav.py that another process started on PORT."
  (%make-server "http" #f port (make-http-client)))

(define (port server) (%server-port server))

(define (stop! server) (processes:stop! (%server-process server)))

(define (host server) (format "127.0.0.1:~a" (%server-port server)))

(define (url server path) (format "~a://127.0.0.1:~a~a" (%server-scheme server) (%server-port server) path))

(define (%control! server path body)
  (let ([response (http-request (%server-client server) "POST" (url server (string-append "/_ctl/" path)) '() (string->utf8 body))])
    (utf8->string (http-response-body response))))

(define (reset! server) (%control! server "reset" ""))

(define (calendar! server key . query)
  "Makes or changes the calendar KEY, QUERY being strings such as name=Work."
  (%control! server (format "calendar/~a?~{~a~^&~}" key query) ""))

(define (event! server key name data) (%control! server (format "event/~a/~a" key name) data))

(define (gone! server key name) (%control! server (format "event/~a/~a?gone=1" key name) ""))

(define (many! server key count template . query)
  "Puts COUNT events of TEMPLATE in the calendar KEY, QUERY giving the year and how many days they spread over."
  (%control! server (format "many/~a?count=~a~{&~a~}" key count query) template))

(define (mode! server key value)
  "Turns on the fault or behaviour KEY with VALUE, or off with an empty one."
  (%control! server (format "mode?key=~a&value=~a" (%encoded key) (%encoded value)) ""))

(define (user! server value) (%control! server (format "user?value=~a" value) ""))

(define (password! server value) (%control! server (format "password?value=~a" value) ""))

(define (%encoded text)
  (let-values ([(out take) (open-string-output-port)])
    (for-each (lambda (byte)
                (if (or (and (>= byte 48) (<= byte 57)) (and (>= byte 65) (<= byte 90)) (and (>= byte 97) (<= byte 122)))
                    (put-char out (integer->char byte))
                    (begin (put-char out #\%)
                      (when (< byte 16) (put-char out #\0))
                      (put-string out (number->string byte 16)))))
      (bytevector->u8-list (string->utf8 text)))
    (take)))

(define (%lines text)
  (let loop ([i 0] [start 0] [lines '()])
    (cond
      [(= i (string-length text)) (reverse (if (= i start) lines (cons (substring text start i) lines)))]
      [(char=? (string-ref text i) #\newline) (loop (+ i 1) (+ i 1) (cons (substring text start i) lines))]
      [else (loop (+ i 1) start lines)])))

(define (requests server)
  "Returns the requests made, each a line of its method, path, host and whether it carried an authorization."
  (%lines (utf8->string (http-response-body (http-request (%server-client server) "GET" (url server "/_ctl/log"))))))

(define (clear-log! server) (%control! server "clear-log" ""))

(define (up! server) (%control! server "up" ""))

(define (release! server) (%control! server "release" ""))

(define (held? server)
  "Returns whether the server holds a request."
  (= 200 (http-response-status (http-request (%server-client server) "GET" (url server "/_ctl/is-held")))))

(define (wait-held! server)
  "Waits until the server holds the request the hold mode names, leaving the main thread to send it."
  (join-task (fork-task (lambda (restore) (%control! server "held" "")))))

(define (text server key name)
  "Returns the data of the event NAME of the calendar KEY, or #f."
  (let ([response (http-request (%server-client server) "GET" (url server (format "/_ctl/get/~a/~a" key (%encoded name))))])
    (and (= 200 (http-response-status response)) (utf8->string (http-response-body response)))))

(define (names server key)
  "Returns the names of the events of the calendar KEY."
  (%lines (utf8->string (http-response-body (http-request (%server-client server) "GET" (url server (format "/_ctl/names/~a" key)))))))

(define (methods server)
  (map (lambda (line)
         (let loop ([i 0]) (if (char=? (string-ref line i) #\space) (substring line 0 i) (loop (+ i 1)))))
    (requests server)))
