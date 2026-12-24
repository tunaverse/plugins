#!tuna
(import (tuna) (test) (test-runner) (test-user) (hooks) (options) (tables) (keys) (languages) (modes) (auto-mode) (buffers)
        (files) (lsp) (lsp-test servers) (minibuffer-test reading) (minibuffer-test screen))

(options:set! lsp:send-changes-delay 0.05)

(define project lsp-test/servers:project)

(define (in-project name) (string-append project "/" name))

(define (said-until n)
  (let ([got '()])
    (test-runner:wait-until (lambda () (set! got (append got (lsp-test/servers:said!))) (>= (length got) n)))
    got))

(define (params-of name method) (lsp-test/servers:ref (lsp-test/servers:last-of name method) "params"))

(test "lsp:make-tcp-contact takes a nonempty host without NUL and a port from 1 to 65535, and makes a contact that cannot change; lsp:tcp-contact->string writes it as host:port, an IPv6 address bracketed"
  (let ([c (lsp:make-tcp-contact "::1" 8123)])
    (check (lsp:tcp-contact? c))
    (check-equal? '("::1" 8123) (list (lsp:tcp-contact-host c) (lsp:tcp-contact-port c)))
    (check (immutable-string? (lsp:tcp-contact-host c)))
    (check-equal? '("[::1]:8123" "127.0.0.1:80") (list (lsp:tcp-contact->string c) (lsp:tcp-contact->string (lsp:make-tcp-contact "127.0.0.1" 80)))))
  (check-raises (test-runner:raised-with 'lsp:tcp-contact->string "not a TCP contact") (lsp:tcp-contact->string '("127.0.0.1" 80)))
  (check (not (lsp:tcp-contact? '("127.0.0.1" 8123))))
  (for-each
    (lambda (host)
      (check-raises (test-runner:raised-with 'lsp:make-tcp-contact "not a nonempty host name or IP address without NUL")
        (lsp:make-tcp-contact host 80)))
    (list "" "local\x0;host" 'localhost))
  (for-each
    (lambda (port)
      (check-raises (test-runner:raised-with 'lsp:make-tcp-contact "not a port number from 1 to 65535")
        (lsp:make-tcp-contact "127.0.0.1" port)))
    (list 0 65536 -1 80.0 "80")))

(test "lsp:server takes a contact where it takes a command"
  (check (lsp:server? (lsp:server (lsp:make-tcp-contact "127.0.0.1" 80))))
  (check-raises (test-runner:raised-with 'lsp:server "neither a program and its arguments, a TCP contact nor a procedure")
    (lsp:server '("127.0.0.1" . 80))))

(define port (lsp-test/servers:listen! "tcp" "127.0.0.1"))

(define (endpoint p) (format "127.0.0.1:~a" p))

(lsp-test/servers:configure! "tcp" '(capabilities ("textDocumentSync" . 2)) '(name . "listener"))

(lsp:define-server listener (lsp:make-tcp-contact "127.0.0.1" port))

(tables:set! lsp:language-servers "fakelang" (list listener))

(hooks:add! lsp-test/servers:fake-mode-hook lsp:ensure)

(define connected '())

(hooks:add! lsp:connected (lambda (c) (set! connected (cons c connected))))

(lsp-test/servers:write-file! (in-project "a.fk") "one\n")

(define a (lsp-test/servers:visit! (in-project "a.fk")))

(lsp-test/servers:wait-for "tcp" "textDocument/didOpen")

(define c (car (lsp:buffer-connections a)))

(test "a server reached by host and port is initialized in the order a server Tuna starts is, with processId null"
  (check-equal? '("initialize" "initialized" "workspace/didChangeConfiguration" "textDocument/didOpen") (lsp-test/servers:methods "tcp"))
  (check-equal? (list 'null (lsp:path->uri (string-append project "/")) "one\n")
                (list (lsp-test/servers:ref (params-of "tcp" "initialize") "processId")
                      (lsp-test/servers:ref (params-of "tcp" "initialize") "rootUri")
                      (lsp-test/servers:ref (params-of "tcp" "textDocument/didOpen") "textDocument" "text")))
  (check-equal? (list c) connected))

(test "lsp:connection-contact is the contact the connection reached, and the title the name the server reports followed by the endpoint"
  (let ([contact (lsp:connection-contact c)])
    (check-equal? (list #t "127.0.0.1" port (format "listener 127.0.0.1:~a" port))
                  (list (lsp:tcp-contact? contact) (lsp:tcp-contact-host contact) (lsp:tcp-contact-port contact) (lsp:connection-title c)))))

(define (show-message text)
  `(("jsonrpc" . "2.0") ("method" . "window/showMessage") ("params" ("type" . 3) ("message" . ,text))))

(test "messages the server writes at once, or a byte at a time, arrive whole and in order"
  (lsp-test/servers:said!)
  (lsp:notify c "fake/send-frames" `(("messages" . ,(vector (show-message "one") (show-message "two") (show-message "three"))) ("together" . #t)))
  (lsp:notify c "fake/send-frames" `(("messages" . ,(vector (show-message "four") (show-message "fïve"))) ("together" . #f)))
  (check-equal? '("listener: one" "listener: two" "listener: three" "listener: four" "listener: fïve") (said-until 5)))

(test "edits not yet sent go to the server before a request lsp:request makes"
  (buffers:replace! a 1 1 "x")
  (check-equal? 'null (lsp:request c "custom/ask" 'null))
  (let ([methods (lsp-test/servers:methods "tcp")])
    (check-equal? '("textDocument/didChange" "custom/ask") (list-tail methods (- (length methods) 2))))
  (check-equal? "x" (lsp-test/servers:ref (params-of "tcp" "textDocument/didChange") "contentChanges" 0 "text")))

(keys:bind! keys:global "C-c s" lsp:start)

(test "C-u lsp:start offers a server's endpoint as its command, and the offer taken keeps the contact"
  (let ([description (tables:ref lsp:servers listener #f)])
    (test-user:press! "C-u C-c s")
    (check-equal? "Shut down the buffer's servers first? (yes or no) " (minibuffer-test/screen:question))
    (test-user:type! "no")
    (test-user:press! "RET")
    (check-equal? (format "Command for ~a: " listener) (minibuffer-test/screen:question))
    (test-user:press! "M-n")
    (check-equal? (endpoint port) (minibuffer-test/reading:input))
    (test-user:press! "RET")
    (check (eq? description (tables:ref lsp:servers listener #f)))
    (check-equal? (list c) (lsp:connections))))

(define port6 (lsp-test/servers:listen! "tcp6" "::1"))

(lsp:define-server six (lsp:make-tcp-contact "::1" (or port6 1)))

(if port6
    (test "a server is reached by an IPv6 address, its endpoint bracketed in the title before and after it reports its name"
      (lsp-test/servers:configure! "tcp6" '(capabilities ("textDocumentSync" . 2)) '(name . "six"))
      (tables:set! lsp:language-servers "fakelang" (list six))
      (lsp-test/servers:write-file! (in-project "six.fk") "six\n")
      (let ([b (files:visit (in-project "six.fk"))])
        (buffers:with-buffer b (lsp:ensure-now))
        (let ([c6 (car (lsp:buffer-connections b))])
          (check-equal? (format "[::1]:~a" port6) (lsp:connection-title c6))
          (lsp-test/servers:wait-for "tcp6" "textDocument/didOpen")
          (check-equal? (list 'null "six\n" (format "six [::1]:~a" port6))
                        (list (lsp-test/servers:ref (params-of "tcp6" "initialize") "processId")
                              (lsp-test/servers:ref (params-of "tcp6" "textDocument/didOpen") "textDocument" "text")
                              (lsp:connection-title c6))))))
    (test-runner:skip-test "a server is reached by an IPv6 address" "this machine cannot listen on ::1"))

(tables:define-table other-keymap)

(hooks:define-hook other-hook)

(modes:define-major-mode other-mode (keymap other-keymap) (hook other-hook))

(languages:define-language "otherlang" (mode other-mode))

(tables:set! auto-mode:file-names "ot" other-mode)

;; Its root is known without a search, in which the first buffer's
;; connection would be made.
(lsp:define-server shared (lsp:make-tcp-contact "127.0.0.1" port) (root (lambda (folder) (in-project ""))))

(test "two languages that list one server share its connection while it is still connecting, which is initialized once"
  (tables:set! lsp:language-servers "fakelang" (list shared))
  (tables:set! lsp:language-servers "otherlang" (list shared))
  (lsp-test/servers:write-file! (in-project "x.fk") "x\n")
  (lsp-test/servers:write-file! (in-project "y.ot") "y\n")
  (let ([initialized (length (lsp-test/servers:of-method "tcp" "initialize"))]
        [opened (length (lsp-test/servers:of-method "tcp" "textDocument/didOpen"))]
        [x (files:visit (in-project "x.fk"))] [y (files:visit (in-project "y.ot"))])
    (buffers:with-buffer x (lsp:ensure-now))
    (buffers:with-buffer y (lsp:ensure-now))
    (let ([pending (lsp:buffer-connections x)])
      (check-equal? (list 1 (endpoint port)) (list (length pending) (lsp:connection-title (car pending))))
      (check-equal? pending (lsp:buffer-connections y)))
    (lsp-test/servers:wait-for "tcp" "textDocument/didOpen" (+ opened 2))
    (check-equal? (+ initialized 1) (length (lsp-test/servers:of-method "tcp" "initialize")))
    (check-equal? '("fakelang" "otherlang")
                  (map (lambda (m) (lsp-test/servers:ref m "params" "textDocument" "languageId"))
                       (list-tail (lsp-test/servers:of-method "tcp" "textDocument/didOpen") opened)))))

(define asked '())

(lsp:define-server rooted
  (lambda (root) (set! asked (cons root asked)) (lsp:make-tcp-contact "127.0.0.1" port))
  (root '("rooted.toml")))

(test "a root procedure's contact gives each root a connection of its own"
  (tables:set! lsp:language-servers "fakelang" (list rooted))
  (for-each (lambda (name) (lsp-test/servers:write-file! (in-project name) ""))
            '("r1/rooted.toml" "r2/rooted.toml" "r1/a.fk" "r2/b.fk"))
  (let ([initialized (length (lsp-test/servers:of-method "tcp" "initialize"))]
        [buffers (map (lambda (name) (files:visit (in-project name))) '("r1/a.fk" "r2/b.fk"))])
    (for-each (lambda (b) (buffers:with-buffer b (lsp:ensure-now))) buffers)
    (lsp-test/servers:wait-for "tcp" "initialize" (+ initialized 2))
    (let ([conns (map (lambda (b) (car (lsp:buffer-connections b))) buffers)])
      (check-equal? (list (in-project "r1/") (in-project "r2/")) (map lsp:connection-root conns))
      (check-equal? (list (in-project "r2/") (in-project "r1/")) asked)
      (check-equal? (list (list "127.0.0.1" port) (list "127.0.0.1" port))
                    (map (lambda (conn) (let ([contact (lsp:connection-contact conn)]) (list (lsp:tcp-contact-host contact) (lsp:tcp-contact-port contact))))
                         conns))
      (check-equal? (map (lambda (r) (lsp:path->uri (in-project r))) '("r1/" "r2/"))
                    (list-sort string<?
                      (map (lambda (m) (lsp-test/servers:ref m "params" "rootUri"))
                           (list-tail (lsp-test/servers:of-method "tcp" "initialize") initialized)))))))

(define second-port (lsp-test/servers:listen! "second" "127.0.0.1"))

(lsp-test/servers:configure! "second" '(capabilities ("textDocumentSync" . 2)) '(name . "second"))

(define target port)

(lsp:define-server moving (lambda (root) (lsp:make-tcp-contact "127.0.0.1" target)))

(keys:bind! keys:global "C-c r" lsp:reconnect)

(test "a buffer does not join a connection whose endpoint its server no longer names, which is said; lsp:reconnect pressed in it closes that connection, asking neither shutdown nor exit, and connects both buffers where the server now names"
  (tables:set! lsp:language-servers "fakelang" (list moving))
  (lsp-test/servers:write-file! (in-project "m1.fk") "m1\n")
  (lsp-test/servers:write-file! (in-project "m2.fk") "m2\n")
  (let ([m1 (files:visit (in-project "m1.fk"))] [opened (length (lsp-test/servers:of-method "tcp" "textDocument/didOpen"))])
    (buffers:with-buffer m1 (lsp:ensure-now))
    (lsp-test/servers:wait-for "tcp" "textDocument/didOpen" (+ opened 1))
    (let ([old (car (lsp:buffer-connections m1))]
          [ended (length (lsp-test/servers:of-method "tcp" "fake/ended"))]
          [endings (map (lambda (m) (length (lsp-test/servers:of-method "tcp" m))) '("shutdown" "exit"))])
      (set! target second-port)
      (lsp-test/servers:said!)
      (let ([m2 (lsp-test/servers:visit! (in-project "m2.fk"))] [said '()])
        (test-runner:wait-for-value (list (format "lsp: ~a's connection for ~a is to ~a, but the server now names ~a; lsp:reconnect connects there"
                                                  moving (in-project "") (endpoint port) (endpoint second-port)))
          (lambda () (set! said (append said (lsp-test/servers:said!))) said))
        (check-equal? (list '() (list old)) (list (lsp:buffer-connections m2) (lsp:buffer-connections m1)))
        (lsp-test/servers:press-until-ended! "C-c r" lsp:reconnect)
        (check-equal? (list (format "listener disconnected from ~a" (endpoint port)) "Reconnected!") (lsp-test/servers:said!))
        (lsp-test/servers:wait-for "tcp" "fake/ended" (+ ended 1))
        (check-equal? endings (map (lambda (m) (length (lsp-test/servers:of-method "tcp" m))) '("shutdown" "exit")))
        (lsp-test/servers:wait-for "second" "textDocument/didOpen" 2)
        (check-equal? (list (in-project "m1.fk") (in-project "m2.fk"))
                      (map (lambda (m) (lsp:uri->path (lsp-test/servers:ref m "params" "textDocument" "uri")))
                           (lsp-test/servers:of-method "second" "textDocument/didOpen")))
        (check (eq? (car (lsp:buffer-connections m1)) (car (lsp:buffer-connections m2))))
        (check-equal? second-port (lsp:tcp-contact-port (lsp:connection-contact (car (lsp:buffer-connections m1)))))))))

(define switched? #f)

(lsp:define-server switching
  (lambda (root) (if switched? (lsp:make-tcp-contact "127.0.0.1" port) (lsp-test/servers:fake-command "switching"))))

(define (string-suffix? suffix s)
  (let ([n (string-length suffix)] [m (string-length s)])
    (and (<= n m) (string=? suffix (substring s (- m n) m)))))

(test "a buffer does not join a connection to a program its server started when the server's procedure now names an endpoint"
  (lsp-test/servers:configure! "switching" '(capabilities ("textDocumentSync" . 2)))
  (tables:set! lsp:language-servers "fakelang" (list switching))
  (lsp-test/servers:write-file! (in-project "s1.fk") "s1\n")
  (lsp-test/servers:write-file! (in-project "s2.fk") "s2\n")
  (let ([s1 (files:visit (in-project "s1.fk"))] [s2 (files:visit (in-project "s2.fk"))])
    (buffers:with-buffer s1 (lsp:ensure-now))
    (lsp-test/servers:wait-for "switching" "textDocument/didOpen")
    (set! switched? #t)
    (lsp-test/servers:said!)
    (buffers:with-buffer s2 (lsp:ensure-now))
    (let ([said (lsp-test/servers:said!)])
      (check-equal? 1 (length said))
      (check (string-suffix? (format ", but the server now names ~a; lsp:reconnect connects there" (endpoint port)) (car said))))
    (check-equal? '(() 1) (list (lsp:buffer-connections s2) (length (lsp:buffer-connections s1))))
    (lsp:shutdown (car (lsp:buffer-connections s1)))))
