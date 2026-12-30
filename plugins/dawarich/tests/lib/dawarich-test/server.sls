#!tuna
(plugin (dawarich-test server))
(import (processes) (test-runner) (libcurl))

(define (%script) (string-append (path-parent (module-file '(dawarich-test server))) "/dawarich.py"))

(define-record-type (%server %make-server server?)
  (sealed #t)
  (fields process port client))

(define key "made-up-key")

(define (start!)
  "Starts the server of dawarich.py."
  (let* ([port #f]
         [process (processes:start "python3" (list (%script))
                    (processes:line-receiver (lambda (line end) (unless port (set! port (string->number line)))))
                    (lambda (status) (void))
                    (processes:options [query-on-exit #f] [separate-stderr #t]))])
    (test-runner:wait-until (lambda () (or port (processes:status process)))
      (lambda () (processes:error-output process)))
    (%make-server process port (make-http-client))))

(define (address server) (format "http://127.0.0.1:~a" (%server-port server)))

(define (stop! server)
  (processes:stop! (%server-process server))
  (test-runner:wait-until (lambda () (processes:status (%server-process server)))))

(define (%control! server what . body)
  (utf8->string
    (http-response-body
      (http-request (%server-client server) "POST" (string-append (address server) "/_ctl/" what) '()
        (string->utf8 (if (null? body) "" (car body)))))))

(define (reset! server) (%control! server "reset"))

(define (mode! server key value)
  "Turns on the fault or behaviour KEY with VALUE, or off with an empty one."
  (%control! server (string-append "mode/" key) value))

(define (%lines text)
  (let loop ([i 0] [start 0] [lines '()])
    (cond
      [(= i (string-length text)) (reverse lines)]
      [(char=? (string-ref text i) #\newline) (loop (+ i 1) (+ i 1) (cons (substring text start i) lines))]
      [else (loop (+ i 1) start lines)])))

(define (requests server)
  "Returns the requests made, each a line of its method, path and query, and whether it carried the key."
  (%lines (%control! server "log")))

(define (wait-held! server)
  "Waits until the server holds the request the hold mode names."
  (join-task (fork-task (lambda (restore) (%control! server "held")))))

(define (release! server) (%control! server "release"))
