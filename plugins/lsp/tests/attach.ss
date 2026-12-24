#!tuna
(import (tuna) (test) (test-runner) (test-user) (hooks) (options) (tables) (buffers) (modes) (languages) (files) (layout) (lsp) (lsp-test servers))

(options:set! lsp:send-changes-delay 0.05)

(define project lsp-test/servers:project)

(define (in-project name) (string-append project "/" name))

(lsp-test/servers:configure! "listed" '(capabilities ("textDocumentSync" . 2)) '(name . "listed"))

(lsp-test/servers:configure! "extra" '(capabilities ("textDocumentSync" . 2)) '(name . "extra"))

(define listed-port (lsp-test/servers:listen! "listed" "127.0.0.1"))

(define extra-port (lsp-test/servers:listen! "extra" "127.0.0.1"))

(lsp:define-server listed (lsp:make-tcp-contact "127.0.0.1" listed-port))

(lsp:define-server extra (lsp:make-tcp-contact "127.0.0.1" extra-port))

(tables:set! lsp:language-servers "fakelang" (list listed))

(hooks:add! lsp-test/servers:fake-mode-hook lsp:ensure)

(define ended '())

(hooks:add! lsp:ended (lambda (c) (set! ended (cons (list (lsp:connection-server c) (lsp:connection-title c)) ended))))

(lsp-test/servers:write-file! (in-project "a.fk") "a\n")

(define a (lsp-test/servers:visit! (in-project "a.fk")))

(lsp-test/servers:wait-for "listed" "textDocument/didOpen")

(define (servers-of b) (map lsp:connection-server (lsp:buffer-connections b)))

(define (opened name) (length (lsp-test/servers:of-method name "textDocument/didOpen")))

(test "lsp:attach! makes the buffer managed by a server its language does not list, beside those it does, and returns the connection"
  (let ([c (lsp:attach! a extra)])
    (check (lsp:connection? c))
    (check-equal? extra (lsp:connection-server c))
    (lsp-test/servers:wait-for "extra" "textDocument/didOpen")
    (check-equal? "a\n" (lsp-test/servers:ref (lsp-test/servers:last-of "extra" "textDocument/didOpen") "params" "textDocument" "text"))
    (check-equal? (list listed extra) (servers-of a))))

(test "attached again, it joins the same connection and opens nothing more"
  (let ([c (car (filter (lambda (c) (eq? extra (lsp:connection-server c))) (lsp:buffer-connections a)))])
    (check (eq? c (lsp:attach! a extra)))
    (test-user:settle)
    (check-equal? 1 (opened "extra"))))

(test "lsp:ensure keeps the attachment, also once the language lists no server"
  (buffers:with-buffer a (lsp:ensure-now))
  (check-equal? (list listed extra) (servers-of a))
  (tables:remove! lsp:language-servers "fakelang")
  (buffers:with-buffer a (lsp:ensure-now))
  (check-equal? (list extra) (servers-of a))
  (tables:set! lsp:language-servers "fakelang" (list listed))
  (buffers:with-buffer a (lsp:ensure-now))
  (check-equal? (list listed extra) (servers-of a)))

(test "lsp:reconnect keeps the attachment on the new connection"
  (let ([c (car (filter (lambda (c) (eq? extra (lsp:connection-server c))) (lsp:buffer-connections a)))])
    (lsp:reconnect c)
    (lsp-test/servers:wait-for "extra" "textDocument/didOpen" 2)
    (buffers:with-buffer a (lsp:ensure-now))
    (check-equal? (list listed extra) (servers-of a))
    (lsp-test/servers:said!)))

(test "lsp:ended is called with a connection disconnected, once its buffers are released, and it still names its server"
  (set! ended '())
  (let ([c (car (filter (lambda (c) (eq? extra (lsp:connection-server c))) (lsp:buffer-connections a)))])
    (lsp:disconnect c)
    (check-equal? (list (list extra (format "extra 127.0.0.1:~a" extra-port))) ended)
    (check-equal? (list listed) (servers-of a))
    (check (not (lsp:connection? c)))
    (lsp-test/servers:said!)))

(test "lsp:ended is called with a connection lost"
  (set! ended '())
  (let ([c (lsp:attach! a extra)])
    (lsp-test/servers:wait-for "extra" "textDocument/didOpen" 3)
    (lsp:notify c "fake/crash" 'null)
    (test-runner:wait-until (lambda () (pair? ended)))
    (check-equal? (list (list extra (format "extra 127.0.0.1:~a" extra-port))) ended)
    (check-equal? (list listed) (servers-of a))
    (lsp-test/servers:said!)))

(test "a change of major mode ends the attachment"
  (let ([c (lsp:attach! a extra)])
    (lsp-test/servers:wait-for "extra" "textDocument/didOpen" 4)
    (buffers:with-buffer a (modes:set-major-mode modes:fundamental a))
    (check (not (memq c (lsp:buffer-connections a))))
    (buffers:with-buffer a (modes:set-major-mode lsp-test/servers:fake-mode a))
    (test-runner:wait-for-value (list listed) (lambda () (servers-of a)))
    (lsp:disconnect c)
    (lsp-test/servers:said!)))

(test "a server whose description now names another endpoint than its live connection is not joined: lsp:attach! says so and returns #f"
  (lsp-test/servers:write-file! (in-project "b.fk") "b\n")
  (let ([c (lsp:attach! a extra)] [b (lsp-test/servers:visit! (in-project "b.fk"))])
    (lsp-test/servers:wait-for "extra" "textDocument/didOpen" 5)
    (lsp-test/servers:said!)
    (tables:set! lsp:servers extra (lsp:server (lsp:make-tcp-contact "127.0.0.1" listed-port)))
    (check-equal? #f (lsp:attach! b extra))
    (check-equal? (list listed) (servers-of b))
    (check-equal? (list (format "lsp: ~a's connection for ~a/ is to 127.0.0.1:~a, but the server now names 127.0.0.1:~a; lsp:reconnect connects there"
                                extra project extra-port listed-port))
                  (lsp-test/servers:said!))
    (lsp:reconnect c)
    (let ([new (car (filter (lambda (c) (eq? extra (lsp:connection-server c))) (lsp:buffer-connections b)))])
      (check-equal? listed-port (lsp:tcp-contact-port (lsp:connection-contact new)))
      (buffers:with-buffer b (lsp:ensure-now))
      (check-equal? (list listed extra) (servers-of b))
      (tables:set! lsp:servers extra (lsp:server (lsp:make-tcp-contact "127.0.0.1" extra-port)))
      (lsp:disconnect new))
    (check-equal? (list listed) (servers-of b))
    (lsp-test/servers:said!)))

(hooks:define-hook other-mode-hook)

(tables:define-table other-keymap)

(modes:define-major-mode other-mode (keymap other-keymap) (hook other-mode-hook))

(languages:define-language "otherlang" (mode other-mode))

(tables:set! lsp:language-servers "otherlang" (list extra))

(hooks:add! other-mode-hook lsp:ensure)

(test "an attached buffer whose new major mode's language lists its server stays managed by that server"
  (layout:switch-to-buffer a)
  (test-user:settle)
  (let ([c (lsp:attach! a extra)])
    (test-runner:wait-until (lambda () (equal? (list listed extra) (servers-of a))))
    (buffers:with-buffer a (modes:set-major-mode other-mode a))
    (test-runner:wait-for-value (list extra) (lambda () (servers-of a)))
    (buffers:with-buffer a (modes:set-major-mode lsp-test/servers:fake-mode a))
    (test-runner:wait-for-value (list listed) (lambda () (servers-of a)))
    (lsp:disconnect c)
    (lsp-test/servers:said!)))

(test "killing an attached buffer ends its attachment: the file visited again gets only its language's servers"
  (lsp-test/servers:write-file! (in-project "k.fk") "k\n")
  (let* ([k (lsp-test/servers:visit! (in-project "k.fk"))] [c (lsp:attach! k extra)])
    (check-equal? (list listed extra) (servers-of k))
    (buffers:kill! k)
    (let ([again (lsp-test/servers:visit! (in-project "k.fk"))])
      (test-runner:wait-until (lambda () (pair? (servers-of again))))
      (check-equal? (list listed) (servers-of again)))
    (lsp:disconnect c)
    (lsp-test/servers:said!)))

(lsp-test/servers:configure! "restarting" '(capabilities ("textDocumentSync" . 2)) '(name . "restarting"))

(lsp:define-server restarting (lsp-test/servers:fake-command "restarting"))

(test "an attachment to a server Tuna started outlasts its automatic restart, and ends with lsp:shutdown"
  (options:set! lsp:autoreconnect #t)
  (let ([c (lsp:attach! a restarting)])
    (lsp-test/servers:wait-for "restarting" "textDocument/didOpen")
    (lsp:notify c "fake/crash" 'null)
    (lsp-test/servers:wait-for "restarting" "textDocument/didOpen" 2)
    (let ([new (car (filter (lambda (c) (eq? restarting (lsp:connection-server c))) (lsp:buffer-connections a)))])
      (check (not (eq? c new)))
      (buffers:with-buffer a (lsp:ensure-now))
      (check-equal? (list listed restarting) (servers-of a))
      (lsp:shutdown new))
    (buffers:with-buffer a (lsp:ensure-now))
    (check-equal? (list listed) (servers-of a)))
  (options:unset! lsp:autoreconnect)
  (lsp-test/servers:said!))

(test "lsp:attach! takes a buffer visiting a file and the name of a defined server"
  (check-raises (test-runner:raised-with 'lsp:attach! "not a buffer visiting a file") (lsp:attach! (buffers:make "*scratch-attach*" "x") extra))
  (check-raises (test-runner:raised-with 'lsp:attach! "not a buffer visiting a file") (lsp:attach! 'a extra))
  (check-raises (test-runner:raised-with 'lsp:attach! "no server is defined as nowhere") (lsp:attach! a 'nowhere)))
