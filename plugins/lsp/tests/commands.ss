#!tuna
(import (tuna) (test) (test-runner) (test-user) (hooks) (options) (tables) (keys) (commands) (buffers) (views) (files) (xref) (jsonrpc)
        (lsp) (lsp-test servers))

(options:set! lsp:send-changes-delay 0.05)

(define project lsp-test/servers:project)

(define path (string-append project "/run.fk"))

(define (configure! . responses)
  (lsp-test/servers:configure! "runner"
    '(capabilities ("textDocumentSync" . 2) ("definitionProvider" . #t) ("executeCommandProvider" ("commands" . #("fake.slow"))))
    `(responses ,@responses)
    '(name . "runner")))

(configure!)

(define port (lsp-test/servers:listen! "runner" "127.0.0.1"))

(lsp:define-server runner (lsp:make-tcp-contact "127.0.0.1" port))

(tables:set! lsp:language-servers "fakelang" (list runner))

(hooks:add! lsp-test/servers:fake-mode-hook lsp:ensure)

(lsp-test/servers:write-file! path "demo/double\n")

(define b (lsp-test/servers:visit! path))

(define c (begin (lsp-test/servers:wait-for "runner" "textDocument/didOpen") (car (lsp:buffer-connections b))))

(define (reports-of thunk)
  (map (lambda (c) (list (condition-who c) (condition-message c))) (test-runner:reports-during thunk 1)))

(define (cancels) (lsp-test/servers:of-method "runner" "$/cancelRequest"))

(test "lsp:request waits as long as its timeout says, and without one as long as the server takes"
  (configure! '("slow/ask" . (delay 1 (("done" . #t)))))
  (check-raises (lambda (e) (jsonrpc:timeout? e)) (lsp:request c "slow/ask" 'null 0.2))
  (check-equal? '(("done" . #t)) (lsp:request c "slow/ask" 'null #f))
  (check-raises (test-runner:raised-with 'lsp:request "not a number of seconds or #f") (lsp:request c "slow/ask" 'null 'soon)))

(test "lsp:execute-command waits for the server past jsonrpc:request-timeout, and cancels nothing"
  (configure! '("workspace/executeCommand" . (delay 1.5 (("ran" . #t)))))
  (options:set! jsonrpc:request-timeout 0.5)
  (let ([before (length (cancels))])
    (lsp:execute-command c '(("command" . "fake.slow") ("arguments" . #((("n" . 1))))))
    (check-equal? "fake.slow" (lsp-test/servers:ref (lsp-test/servers:last-of "runner" "workspace/executeCommand") "params" "command"))
    (test-user:settle)
    (check-equal? before (length (cancels))))
  (options:unset! jsonrpc:request-timeout))

(commands:define-command (run-slow)
  "Runs the fake server's slow command."
  (lsp:execute-command (car (lsp:buffer-connections (buffers:current))) '(("command" . "fake.slow"))))

(keys:bind! keys:global "C-c s" run-slow)

(test "C-g quits a command waiting for workspace/executeCommand and sends $/cancelRequest for it"
  (configure! '("workspace/executeCommand" . (hold "run" (("ran" . #t)))))
  (let ([asked (length (lsp-test/servers:of-method "runner" "workspace/executeCommand"))] [cancelled (length (cancels))])
    (test-user:press! "C-c s")
    (lsp-test/servers:wait-for "runner" "workspace/executeCommand" (+ asked 1))
    (test-user:press! "C-g")
    (test-runner:wait-until (lambda () (> (length (cancels)) cancelled)))
    (check-equal? (lsp-test/servers:ref (lsp-test/servers:last-of "runner" "workspace/executeCommand") "id")
                  (lsp-test/servers:ref (car (last-pair (cancels))) "params" "id"))
    (lsp:notify c "fake/release" '(("key" . "run")))))

(define (location uri line from to)
  `(("uri" . ,uri) ("range" ("start" ("line" . ,line) ("character" . ,from)) ("end" ("line" . ,line) ("character" . ,to)))))

(test "definitions at places Tuna cannot open, as a URI of another scheme, are left out of those it can"
  (configure! `("textDocument/definition" . #(,(location "stardust://namespaces/live/demo" 0 0 0) ,(location (lsp:path->uri path) 0 5 11))))
  (views:set-point! (lsp-test/servers:view) 2)
  (lsp-test/servers:press-until-ended! "M-." xref:find-definitions)
  (check-equal? 6 (views:point (lsp-test/servers:view))))

(test "when every definition is at such a place, M-. says where it is"
  (configure! `("textDocument/definition" . ,(location "stardust://namespaces/live/demo" 0 0 0)))
  (views:set-point! (lsp-test/servers:view) 2)
  (check-equal? '((lsp "The definition is at stardust://namespaces/live/demo, which Tuna cannot open"))
                (reports-of (lambda () (lsp-test/servers:press-until-ended! "M-." xref:find-definitions) (test-user:settle))))
  (configure! `("textDocument/definition" . #(,(location "stardust://entities/81" 0 0 0) ,(location "jdt://x/y" 0 0 0))))
  (check-equal? '((lsp "The definitions are at stardust://entities/81, jdt://x/y, which Tuna cannot open"))
                (reports-of (lambda () (lsp-test/servers:press-until-ended! "M-." xref:find-definitions) (test-user:settle)))))

(lsp-test/servers:configure! "late"
  '(capabilities ("textDocumentSync" . 2) ("positionEncoding" . "utf-8")) '(held-initialize . "init") '(responses ("custom/ask" ("ok" . #t)))
  '(name . "late"))

(define late-port (lsp-test/servers:listen! "late" "127.0.0.1"))

(lsp:define-server late (lsp:make-tcp-contact "127.0.0.1" late-port))

(define (late-methods) (remove "fake/release" (lsp-test/servers:methods "late")))

(test "lsp:request and lsp:notify on a connection whose server has not answered initialize wait for the answer, and are sent after it"
  (let ([lc (lsp:attach! b late)] [answer #f])
    (lsp-test/servers:wait-for "late" "initialize")
    (spawn-task (lambda (restore) (lsp:notify lc "custom/notice" 'null) (set! answer (lsp:request lc "custom/ask" 'null))))
    (test-user:settle)
    (check-equal? '("initialize") (late-methods))
    (jsonrpc:notify lc "fake/release" '(("key" . "init")))
    (test-runner:wait-until (lambda () answer))
    (check-equal? '(("ok" . #t)) answer)
    (check-equal? '("initialize" "initialized" "workspace/didChangeConfiguration" "textDocument/didOpen" "custom/notice" "custom/ask")
                  (late-methods))
    (lsp:disconnect lc)
    (lsp-test/servers:said!)))

(test "a request waiting for initialize fails with the connection's end when the connection ends first"
  (let ([lc (lsp:attach! b late)] [failed #f])
    (lsp-test/servers:wait-for "late" "initialize" 2)
    (spawn-task (lambda (restore) (guard (e [(jsonrpc:ended? e) (set! failed e)]) (lsp:request lc "custom/ask" 'null))))
    (test-user:settle)
    (lsp:disconnect lc)
    (test-runner:wait-until (lambda () failed))
    (check (jsonrpc:ended? failed))
    (lsp-test/servers:said!)))

(test "lsp:range and lsp:range-bounds wait for initialize's answer, which chooses the unit positions are counted in"
  (lsp-test/servers:write-file! (string-append project "/wide.fk") "\x00e9; x\n")
  (let* ([w (lsp-test/servers:visit! (string-append project "/wide.fk"))] [lc (lsp:attach! w late)] [range #f] [bounds #f])
    (lsp-test/servers:wait-for "late" "initialize" 3)
    (spawn-task
      (lambda (restore)
        (set! range (lsp:range lc w 3 3))
        (set! bounds (call-with-values (lambda () (lsp:range-bounds lc w range (buffers:version w))) list))))
    (test-user:settle)
    (check-equal? #f range)
    (jsonrpc:notify lc "fake/release" '(("key" . "init")))
    (test-runner:wait-until (lambda () bounds))
    (check-equal? '(("start" ("line" . 0) ("character" . 3)) ("end" ("line" . 0) ("character" . 3))) range)
    (check-equal? '(3 3) bounds)
    (lsp:disconnect lc)
    (lsp-test/servers:said!)))
