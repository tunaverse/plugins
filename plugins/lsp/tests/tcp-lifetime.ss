#!tuna
(import (tuna) (test) (test-runner) (test-user) (hooks) (options) (tables) (keys) (buffers) (files) (diagnostics) (jsonrpc) (views)
        (lsp) (lsp-test servers) (net) (net tcp))

(options:set! lsp:send-changes-delay 0.05)

(define project lsp-test/servers:project)

(define (in-project name) (string-append project "/" name))

(define (said-until n)
  (let ([got '()])
    (test-runner:wait-until (lambda () (set! got (append got (lsp-test/servers:said!))) (>= (length got) n)))
    got))

(define (count method) (length (lsp-test/servers:of-method "tcp" method)))

(define (endings) (list (count "shutdown") (count "exit")))

;; The listener records a connection's end after every message the client
;; sent, so what a closed connection sent is all recorded once it has.
(define (closed-after ended) (lsp-test/servers:wait-for "tcp" "fake/ended" (+ ended 1)))

(define (string-prefix? prefix s)
  (and (>= (string-length s) (string-length prefix)) (string=? prefix (substring s 0 (string-length prefix)))))

(define port (lsp-test/servers:listen! "tcp" "127.0.0.1"))

(define endpoint (format "127.0.0.1:~a" port))

(lsp-test/servers:configure! "tcp" '(capabilities ("textDocumentSync" . 2)) '(name . "listener") '(responses ("fake/hang-up" hang-up)))

(lsp:define-server listener (lsp:make-tcp-contact "127.0.0.1" port))

(tables:set! lsp:language-servers "fakelang" (list listener))

(hooks:add! lsp-test/servers:fake-mode-hook lsp:ensure)

(keys:bind! keys:global "C-c r" lsp:reconnect)

(keys:bind! keys:global "C-c s" lsp:start)

(lsp-test/servers:write-file! (in-project "a.fk") "one\n")

(define a (lsp-test/servers:visit! (in-project "a.fk")))

(lsp-test/servers:wait-for "tcp" "textDocument/didOpen")

(define (publish!)
  (lsp-test/servers:publish! (car (lsp:buffer-connections a)) (in-project "a.fk")
    '((("range" ("start" ("line" . 0) ("character" . 0)) ("end" ("line" . 0) ("character" . 3))) ("message" . "bad"))))
  (test-runner:wait-until (lambda () (pair? (diagnostics:in a)))))

(test "a request whose answer the server's end cuts off fails, and the lost connection releases its buffers and clears their diagnostics, says so, and is not made again whatever lsp:autoreconnect says"
  (options:set! lsp:autoreconnect #t)
  (publish!)
  (lsp-test/servers:said!)
  (check-equal? 'ended (guard (e [(jsonrpc:ended? e) 'ended]) (lsp:request (car (lsp:buffer-connections a)) "fake/hang-up" 'null)))
  (check-equal? (list (format "listener lost its connection to ~a; lsp:reconnect connects again" endpoint)) (lsp-test/servers:said!))
  (check-equal? '(() #f ()) (list (lsp:connections) (lsp:managed? a) (diagnostics:in a)))
  (check-equal? 1 (count "initialize"))
  (options:unset! lsp:autoreconnect))

(test "lsp:reconnect in a buffer of a lost connection connects again, reopens its buffers with their text now, sends no request again, and says so once initialized"
  (buffers:replace! a 1 1 "new ")
  (lsp-test/servers:press-until-ended! "C-c r" lsp:reconnect)
  (check-equal? '("Reconnected!") (lsp-test/servers:said!))
  (let ([c (car (lsp:buffer-connections a))])
    (check-equal? (list (string-append "listener " endpoint) #t) (list (lsp:connection-title c) (lsp:managed? a))))
  (lsp-test/servers:wait-for "tcp" "textDocument/didOpen" 2)
  (check-equal? '(2 1 "new one\n")
                (list (count "initialize") (count "fake/hang-up")
                      (lsp-test/servers:ref (lsp-test/servers:last-of "tcp" "textDocument/didOpen") "params" "textDocument" "text"))))

(test "lsp:start, told to shut the buffer's servers down first, closes a connection to a server reached by host and port, asking neither shutdown nor exit, and connects again"
  (let ([before (endings)] [ended (count "fake/ended")] [initialized (count "initialize")] [old (car (lsp:buffer-connections a))])
    (lsp-test/servers:said!)
    (test-user:press! "C-c s")
    (test-user:type! "yes")
    (lsp-test/servers:press-until-ended! "RET" lsp:start)
    (closed-after ended)
    (lsp-test/servers:wait-for "tcp" "initialize" (+ initialized 1))
    (check-equal? before (endings))
    (check-equal? (list (format "listener disconnected from ~a" endpoint)) (lsp-test/servers:said!))
    (let ([new (lsp:buffer-connections a)])
      (check-equal? '(1 #f) (list (length new) (eq? old (car new)))))))

(test "lsp:shutdown asks a server reached by host and port to shut down and exit, then closes the connection"
  (test-runner:wait-until (lambda () (equal? (string-append "listener " endpoint) (lsp:connection-title (car (lsp:buffer-connections a))))))
  (lsp-test/servers:said!)
  (lsp:shutdown (car (lsp:buffer-connections a)))
  (check-equal? '(() #f) (list (lsp:connections) (lsp:managed? a)))
  (check-equal? (list "Asking listener politely to terminate" (format "listener disconnected from ~a" endpoint)) (lsp-test/servers:said!))
  (lsp-test/servers:wait-for "tcp" "exit")
  (let ([methods (lsp-test/servers:methods "tcp")])
    (check-equal? '("textDocument/didClose" "shutdown" "exit") (list-tail methods (- (length methods) 3)))))

(test "lsp:shutdown-all asks a server reached by host and port to shut down and exit, then closes the connection"
  (let ([opened (count "textDocument/didOpen")] [before (endings)])
    (buffers:with-buffer a (lsp:ensure-now))
    (lsp-test/servers:wait-for "tcp" "textDocument/didOpen" (+ opened 1))
    (lsp:shutdown-all)
    (check-equal? '(() #f) (list (lsp:connections) (lsp:managed? a)))
    (lsp-test/servers:wait-for "tcp" "exit" (+ (cadr before) 1))
    (check-equal? (map (lambda (n) (+ n 1)) before) (endings))))

(test "lsp:disconnect closes the connection, asking neither shutdown nor exit, releases its buffers and clears their diagnostics; the listener accepts again"
  (let ([opened (count "textDocument/didOpen")] [initialized (count "initialize")])
    (buffers:with-buffer a (lsp:ensure-now))
    (lsp-test/servers:wait-for "tcp" "textDocument/didOpen" (+ opened 1))
    (publish!)
    (lsp-test/servers:said!)
    (let ([before (endings)] [ended (count "fake/ended")] [closed (count "textDocument/didClose")])
      (lsp:disconnect (car (lsp:buffer-connections a)))
      (check-equal? '(() #f ()) (list (lsp:connections) (lsp:managed? a) (diagnostics:in a)))
      (check-equal? (list (format "listener disconnected from ~a" endpoint)) (lsp-test/servers:said!))
      (closed-after ended)
      (check-equal? (list before (+ closed 1)) (list (endings) (count "textDocument/didClose"))))
    (buffers:with-buffer a (lsp:ensure-now))
    (lsp-test/servers:wait-for "tcp" "textDocument/didOpen" (+ opened 2))
    (check-equal? (+ initialized 2) (count "initialize"))))

(test "with lsp:autoshutdown?, killing a connection's last buffer closes it, asking neither shutdown nor exit"
  (options:set! lsp:autoshutdown? #t)
  (let ([before (endings)] [ended (count "fake/ended")] [closed (count "textDocument/didClose")])
    (buffers:kill! a)
    (test-runner:wait-until (lambda () (null? (lsp:connections))))
    (closed-after ended)
    (check-equal? (list before (+ closed 1)) (list (endings) (count "textDocument/didClose"))))
  (options:unset! lsp:autoshutdown?))

(test "with lsp:connect-timeout +inf.0, a connection waits for its server without a deadline, and lsp:disconnect still ends it"
  (options:set! lsp:connect-timeout +inf.0)
  (lsp-test/servers:write-file! (in-project "i.fk") "i\n")
  (let ([opened (count "textDocument/didOpen")] [i (files:visit (in-project "i.fk"))])
    (buffers:with-buffer i (lsp:ensure-now))
    (lsp-test/servers:wait-for "tcp" "textDocument/didOpen" (+ opened 1))
    (check-equal? (string-append "listener " endpoint) (lsp:connection-title (car (lsp:buffer-connections i))))
    (lsp:disconnect (car (lsp:buffer-connections i)))
    (check-equal? '(() #f) (list (lsp:connections) (lsp:managed? i))))
  (options:unset! lsp:connect-timeout))

(test "lsp:disconnect while the server has yet to answer initialize closes the connection, with no error"
  (lsp-test/servers:configure! "tcp" '(capabilities ("textDocumentSync" . 2)) '(name . "listener") '(unanswered-initialize . #t))
  (lsp-test/servers:write-file! (in-project "s.fk") "s\n")
  (let ([initialized (count "initialize")] [s (files:visit (in-project "s.fk"))])
    (buffers:with-buffer s (lsp:ensure-now))
    (lsp-test/servers:wait-for "tcp" "initialize" (+ initialized 1))
    (lsp-test/servers:said!)
    (check-equal? '() (test-runner:reports-during
                        (lambda ()
                          (lsp:disconnect (car (lsp:buffer-connections s)))
                          (test-runner:wait-for-batch))))
    (check-equal? (list (list (format "lsp: ~a disconnected from ~a" listener endpoint)) '() #f)
                  (list (lsp-test/servers:said!) (lsp:connections) (lsp:managed? s))))
  (lsp-test/servers:configure! "tcp" '(capabilities ("textDocumentSync" . 2)) '(name . "listener")))

(define (free-port host)
  (let ([s (tcp-bind host 0)])
    (let-values ([(address port) (tcp-socket-address s)])
      (socket-close! s)
      port)))

(define refused-port (free-port "127.0.0.1"))

(lsp:define-server refused (lsp:make-tcp-contact "127.0.0.1" refused-port))

(test "a refused connection is said, naming the server and the endpoint, and leaves no connection"
  (tables:set! lsp:language-servers "fakelang" (list refused))
  (lsp-test/servers:write-file! (in-project "r.fk") "r\n")
  (lsp-test/servers:said!)
  (let ([r (lsp-test/servers:visit! (in-project "r.fk"))])
    (let ([said (said-until 1)])
      (check-equal? 1 (length said))
      (check (string-prefix? (format "lsp: ~a could not connect to 127.0.0.1:~a: " refused refused-port) (car said))))
    (check-equal? '(() #f) (list (lsp:connections) (lsp:managed? r)))))

(define full-port (lsp-test/servers:listen! "full" "127.0.0.1" #t))

(lsp:define-server unanswered (lsp:make-tcp-contact "127.0.0.1" (or full-port 1)))

(if full-port
    (test "a connection never accepted is given up after lsp:connect-timeout, said, and leaves no connection; meanwhile its title is its endpoint"
      (options:set! lsp:connect-timeout 0.3)
      (tables:set! lsp:language-servers "fakelang" (list unanswered))
      (lsp-test/servers:write-file! (in-project "u.fk") "u\n")
      (lsp-test/servers:said!)
      (let ([u (files:visit (in-project "u.fk"))])
        (buffers:with-buffer u (lsp:ensure-now))
        (check-equal? (list (format "127.0.0.1:~a" full-port)) (map lsp:connection-title (lsp:connections)))
        (let ([said (said-until 1)])
          (check-equal? 1 (length said))
          (check (string-prefix? (format "lsp: ~a could not connect to 127.0.0.1:~a: " unanswered full-port) (car said))))
        (check-equal? '(() #f) (list (lsp:connections) (lsp:managed? u))))
      (options:unset! lsp:connect-timeout))
    (test-runner:skip-test "a connection never accepted is given up after lsp:connect-timeout" "this system would not fill a listener's backlog"))

(test "Tuna exits while a connection waits to read, telling the server nothing"
  (let ([home (string-append (getenv "HOME") "/exiting")])
    (test-runner:make-home! home)
    (let-values ([(status errors) (test-runner:run-file "tcp/exit.ss" home)])
      (check-equal? '(0 "") (list status errors)))
    (check-equal? '("initialize" "initialized" "workspace/didChangeConfiguration" "textDocument/didOpen")
                  (remove "fake/ended" (map (lambda (m) (lsp-test/servers:ref m "method")) (lsp-test/servers:received "tcp" home))))))

(define (status)
  (test-user:settle)
  (let ([shown (test-user:elements (test-user:screen) "lsp-status")])
    (and (pair? shown) (test-user:element-text (car shown)))))

(define (click-server! text)
  (test-user:click-element!
    (find (lambda (e) (equal? text (test-user:element-text e))) (test-user:elements (test-user:screen) "lsp-status-server"))))

(test "a lost connection shows in the status line as lost until a click on it connects it again"
  (tables:set! lsp:language-servers "fakelang" (list listener))
  (lsp-test/servers:configure! "tcp" '(capabilities ("textDocumentSync" . 2)) '(name . "listener") '(responses ("fake/hang-up" hang-up)))
  (lsp-test/servers:write-file! (in-project "l.fk") "l\n")
  (let ([opened (count "textDocument/didOpen")] [initialized (count "initialize")] [l (lsp-test/servers:visit! (in-project "l.fk"))])
    (lsp-test/servers:wait-for "tcp" "textDocument/didOpen" (+ opened 1))
    (check-equal? (format "listener ~a " endpoint) (status))
    (guard (e [(jsonrpc:ended? e) 'ended]) (lsp:request (car (lsp:buffer-connections l)) "fake/hang-up" 'null))
    (test-runner:wait-until (lambda () (null? (lsp:buffer-connections l))))
    (check-equal? (format "listener ~a lost " endpoint) (status))
    (click-server! (format "listener ~a lost" endpoint))
    (lsp-test/servers:wait-for "tcp" "initialize" (+ initialized 1))
    (test-runner:wait-until (lambda () (equal? (format "listener ~a " endpoint) (status))))
    (lsp:disconnect (car (lsp:buffer-connections l)))
    (check-equal? #f (status))))

(lsp:define-server beside (lsp-test/servers:fake-command "beside"))

(test "in a buffer with a lost connection and a live one, a click on each acts on it: the live one's log shows and the lost one stays lost"
  (tables:set! lsp:language-servers "fakelang" (list listener beside))
  (lsp-test/servers:configure! "beside" '(capabilities ("textDocumentSync" . 2)) '(name . "beside"))
  (lsp-test/servers:write-file! (in-project "m.fk") "m\n")
  (let ([m (lsp-test/servers:visit! (in-project "m.fk"))] [lost (format "listener ~a lost" endpoint)])
    (test-runner:wait-until (lambda () (equal? (format "listener ~a beside " endpoint) (status))) status)
    (guard (e [(jsonrpc:ended? e) 'ended]) (lsp:request (car (lsp:buffer-connections m)) "fake/hang-up" 'null))
    (test-runner:wait-until (lambda () (equal? (string-append lost " beside ") (status))) status)
    (let ([initialized (count "initialize")] [log (jsonrpc:events-buffer (car (lsp:buffer-connections m)))])
      (click-server! "beside")
      (check (pair? (views:showing log)))
      (check-equal? (string-append lost " beside ") (status))
      (check-equal? initialized (count "initialize"))
      (click-server! lost)
      (lsp-test/servers:wait-for "tcp" "initialize" (+ initialized 1))
      (test-runner:wait-until (lambda () (= 2 (length (lsp:buffer-connections m))))))))
