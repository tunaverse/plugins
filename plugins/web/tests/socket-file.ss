#!tuna
(import (tuna) (test) (test-runner) (web) (options) (tables) (processes) (web-test http))

(define socket (string-append (getenv "HOME") "/web.sock"))

;; curl's status code, its body in FILE. HEADERS are "Name: value".
(define (fetch path . arguments)
  (let-values ([(status output errors)
                (processes:run "curl"
                  (append (list "--silent" "--max-time" "20" "--unix-socket" socket "--output" "body" "--write-out" "%{http_code}")
                          arguments (list (string-append "http://localhost" path)))
                  "" (processes:options [directory (getenv "HOME")] [separate-stderr #t]))])
    (string->number (utf8->string output))))

(define (body) (call-with-port (open-file-input-port (string-append (getenv "HOME") "/body")) get-bytevector-all))

(define (status . headers)
  (apply fetch "/web/tuna.js" (apply append (map (lambda (h) (list "--header" h)) headers))))

(define (listening?) (file-exists? socket #f))

(define (reported-by thunk)
  (map (lambda (c) (apply format (condition-message c) (condition-irritants c)))
       (test-runner:reports-during (lambda () (thunk) (test-runner:wait-for-batch)))))

(test-runner:wait-until (lambda () (web:url)))
(define old-port (web-test/http:url-port (web:url)))

(test "web:socket-file moves web from its port to a socket file only this user can open, and web:url names no address"
  (options:set! web:socket-file socket)
  (test-runner:wait-until listening?)
  (test-runner:wait-for-batch)
  (check-equal? #o600 (get-mode socket))
  (check-equal? #f (web:url))
  (check-equal? 200 (status))
  (check-equal? "cannot connect"
    (guard (e [(error? e) (condition-message e)]) (web-test/http:on-port old-port (lambda () (web-test/http:get "/"))))))

(test "the page comes over it with its first screen"
  (check-equal? 200 (fetch "/"))
  (check (fx> (bytevector-length (body)) 0)))

(test "a request names localhost and comes from tuna://localhost or no page; any other Host or Origin gets 403, a page of http://localhost included"
  (check-equal? '(200 200 403 403)
    (list (status "Origin: tuna://localhost") (status "Host: LOCALHOST") (status "Host: evil.example")
          (status (format "Host: 127.0.0.1:~a" old-port))))
  (check-equal? '(403 403 403 403 403)
    (map (lambda (origin) (status (string-append "Origin: " origin)))
         '("http://evil.example" "null" "http://localhost" "https://localhost" "tuna://localhost.evil.example")))
  (check-equal? 403 (fetch "/input" "--header" "Origin: https://evil.example" "--data" "{}")))

(test "web:hosts names more hosts there too, with their origins"
  (options:set! web:hosts '("tuna.example.ts.net"))
  (check-equal? '(200 200 403)
    (list (status "Host: tuna.example.ts.net") (status "Host: tuna.example.ts.net" "Origin: https://tuna.example.ts.net")
          (status "Origin: tuna://tuna.example.ts.net")))
  (options:unset! web:hosts)
  (check-equal? '(403 200) (list (status "Host: tuna.example.ts.net") (status))))

(define uploaded (box #f))

(tables:set! web:upload-handlers "keep" (lambda (client bytes) (set-box! uploaded bytes)))

(test "an upload's bytes come over it whole"
  (let ([bytes (make-bytevector 3000000)] [file (string-append (getenv "HOME") "/upload")])
    (do ([i 0 (fx+ i 1)]) ((fx= i 3000000)) (bytevector-u8-set! bytes i (fxand (fx* i 7) 255)))
    (call-with-port (open-file-output-port file) (lambda (p) (put-bytevector p bytes)))
    (fetch "/")
    (let* ([page (utf8->string (body))] [mark "data-tuna-client=\""]
           [start (let loop ([i 0])
                    (if (string=? mark (substring page i (fx+ i (string-length mark)))) (fx+ i (string-length mark)) (loop (fx+ i 1))))])
      (check-equal? 204
        (fetch "/upload/keep" "--header" (string-append "Tuna-Client: " (substring page start (fx+ start 32)))
          "--data-binary" (string-append "@" file)))
      (check (equal? bytes (unbox uploaded))))))

(test "another Tuna told to listen on the same file reports that one listens there, and this one goes on"
  (let ([home (string-append (getenv "HOME") "/second")])
    (mkdir home)
    (call-with-output-file (string-append home "/first-socket") (lambda (p) (write socket p)))
    (let-values ([(status errors) (test-runner:run-file "socket-file/second.ss" home)])
      (check-equal? '(0 "") (list status errors))))
  (check-equal? 200 (status)))

(test "a file that is not a socket is reported and left alone; the port comes back with #f, and the socket file goes"
  (let ([notes (string-append (getenv "HOME") "/notes.txt")])
    (call-with-output-file notes (lambda (p) (put-string p "notes")))
    (check-equal? (list (format "~a is not a socket, so it is left alone" notes))
      (reported-by (lambda () (options:set! web:socket-file notes))))
    (check-equal? "notes" (call-with-input-file notes get-string-all))
    (check (not (listening?)))
    (options:set! web:socket-file #f)
    (test-runner:wait-until (lambda () (web:url)))))

(test "web:socket-file takes a file's name or #f"
  (let ([refused-value? (lambda (c) (and (who-condition? c) (eq? 'options:set! (condition-who c))))])
    (for-each (lambda (v) (check-raises refused-value? (options:set! web:socket-file v)))
      (list "" "~other/web.sock" 'web.sock "a\x0;b"))))

(test "TUNA_WEB_SOCKET is the option's default, unless it is empty, with no line in init.ss for it"
  (let ([home (string-append (getenv "HOME") "/by-variable")])
    (define (run variable)
      (let-values ([(status output errors)
                    (processes:run (car (command-line)) '() ""
                      (processes:options [directory home] [separate-stderr #t]
                        [environment (cons (cons "TUNA_WEB_SOCKET" variable) (test-runner:home-environment home))]))])
        (list status (utf8->string output) (utf8->string errors))))
    (test-runner:make-home! home "socket-file/by-variable.ss")
    (check-equal? '(0 "Tuna is at app.sock\n(\"app.sock\" #t #f)\n" "") (run "app.sock"))
    (check-equal? '(0 #t "")
      (let ([r (run "")]) (list (car r) (string=? "Tuna is at http://127.0.0.1:" (substring (cadr r) 0 28)) (caddr r))))))
