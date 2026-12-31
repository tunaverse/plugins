#!tuna
(plugin (activities-garmin-test server))
(import (processes) (test-runner) (libcurl) (json))

(define (%script) (string-append (path-parent (module-file '(activities-garmin-test server))) "/garmin.py"))

(define-record-type (%server %make-server server?)
  (sealed #t)
  (fields process port client))

(define key "made-up-key-0123456789")

(define (start! . arguments)
  "Starts the made-up Garmin of garmin.py, ARGUMENTS being its command line's."
  (let* ([port #f]
         [process (processes:start "python3" (cons (%script) arguments)
                    (processes:line-receiver (lambda (line end) (unless port (set! port (string->number line)))))
                    (lambda (status) (void))
                    (processes:options [query-on-exit #f] [separate-stderr #t]))])
    (test-runner:wait-until (lambda () (or port (processes:status process)))
      (lambda () (processes:error-output process)))
    (%make-server process port (make-http-client))))

(define (attach port)
  "Returns the server of garmin.py that another process started on PORT."
  (%make-server #f port (make-http-client)))

(define (port server) (%server-port server))

(define (host server) (format "http://127.0.0.1:~a" (%server-port server)))

(define (stop! server) (processes:stop! (%server-process server)))

(define (%send! server action object)
  (utf8->string (http-response-body
                  (http-request (%server-client server) "POST"
                    (string-append (host server) "/_ctl/" action) '() (json->bytevector object)))))

(define (control! server action . pairs)
  "Has the server do ACTION, PAIRS being the names and values it takes, and returns what it answers."
  (%send! server action pairs))

(define (requests server)
  "Returns the requests made, each a line of its method, path and the kind of its authorization."
  (let ([text (utf8->string (http-response-body (http-request (%server-client server) "GET" (string-append (host server) "/_ctl/log"))))])
    (let loop ([i 0] [start 0] [lines '()])
      (cond
        [(= i (string-length text)) (reverse (if (= i start) lines (cons (substring text start i) lines)))]
        [(char=? (string-ref text i) #\newline) (loop (+ i 1) (+ i 1) (cons (substring text start i) lines))]
        [else (loop (+ i 1) start lines)]))))
