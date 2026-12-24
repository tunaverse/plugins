#!tuna
(import (tuna) (test) (test-runner) (test-user) (hooks) (options) (tables) (timers) (modes) (buffers) (views) (layout)
        (files) (minibuffer) (lsp) (lsp-test servers) (projects-test trees))

(options:set! lsp:send-changes-delay 0.05)

;; The claims are that nothing is started or said, so the check waits a
;; while first.
(define (a-while) (projects-test/trees:wait-for-finding) (timers:sleep 0.2) (test-user:settle))

(lsp:define-server alpha (lsp-test/servers:fake-command "alpha"))

(lsp:define-server beta (lsp-test/servers:fake-command "beta"))

(lsp-test/servers:configure! "alpha" '(capabilities ("textDocumentSync" . 2)))

(lsp-test/servers:configure! "beta" '(capabilities ("textDocumentSync" . 2)))

(tables:set! lsp:language-servers "fakelang" (list alpha))

(hooks:add! lsp-test/servers:fake-mode-hook lsp:ensure)

(define (path name) (string-append lsp-test/servers:project "/" name))

(for-each (lambda (name) (lsp-test/servers:write-file! (path name) "one\n")) '("a.fk" "b.fk" "c.fk" "d.fk" "e.fk" "f.fk"))

(define a (files:visit (path "a.fk")))

(test "a buffer whose mode hook calls lsp:ensure starts no server while no view draws it"
  (a-while)
  (check-equal? '(() #f) (list (lsp:connections) (lsp:managed? a))))

(test "a view switched to the buffer starts its server"
  (layout:switch-to-buffer a)
  (lsp-test/servers:wait-for "alpha" "textDocument/didOpen")
  (check (lsp:managed? a)))

(define (servers-of b) (map lsp:connection-server (lsp:buffer-connections b)))

(test "lsp:ensure in a buffer a view draws manages it once its project is found"
  (tables:set! lsp:language-servers "fakelang" (list alpha beta))
  (buffers:with-buffer a (lsp:ensure))
  (test-runner:wait-for-value (list alpha beta) (lambda () (servers-of a)))
  (tables:set! lsp:language-servers "fakelang" (list alpha))
  (buffers:with-buffer a (lsp:ensure))
  (test-runner:wait-for-value (list alpha) (lambda () (servers-of a))))

(define resumes '())

(lsp:define-server waiting (lsp-test/servers:fake-command "alpha")
  (root (lambda (folder) (suspend (lambda (resume) (set! resumes (cons resume resumes)))))))

(define (find-root!) (let ([resume (car resumes)]) (set! resumes (cdr resumes)) (resume (lambda () #f))))

(test "a buffer that changed while its root was looked for is left alone, and the last of two that look serves it, once"
  (let* ([b (files:visit (path "waiting.fk"))] [count (length (lsp:connections))])
    (tables:set! lsp:language-servers "fakelang" (list waiting))
    (layout:switch-to-buffer b)
    (test-runner:wait-until (lambda () (= 1 (length resumes))))
    (modes:set-major-mode modes:fundamental b)
    (find-root!)
    (a-while)
    (check-equal? (list '() count) (list (servers-of b) (length (lsp:connections))))
    (modes:set-major-mode lsp-test/servers:fake-mode b)
    (test-runner:wait-until (lambda () (= 1 (length resumes))))
    (buffers:with-buffer b (lsp:ensure))
    (test-runner:wait-until (lambda () (= 2 (length resumes))))
    (find-root!)
    (test-runner:wait-for-value (list waiting) (lambda () (servers-of b)))
    (find-root!)
    (a-while)
    (check-equal? (list (list waiting) (+ count 1)) (list (servers-of b) (length (lsp:connections))))
    (buffers:kill! b)
    (tables:set! lsp:language-servers "fakelang" (list alpha))
    (layout:switch-to-buffer a)))

(test "a file renamed while its root was looked for is served under its new name"
  (lsp-test/servers:write-file! (path "old.fk") "one\n")
  (tables:set! lsp:language-servers "fakelang" (list waiting))
  (let ([b (files:visit (path "old.fk"))])
    (layout:switch-to-buffer b)
    (test-runner:wait-until (lambda () (= 1 (length resumes))))
    (files:rename-file (path "old.fk") (path "new.fk"))
    (find-root!)
    (test-runner:wait-until (lambda () (= 1 (length resumes))))
    (find-root!)
    (test-runner:wait-for-value (list waiting) (lambda () (servers-of b)))
    (buffers:kill! b)
    (tables:set! lsp:language-servers "fakelang" (list alpha))
    (layout:switch-to-buffer a)))

(test "a buffer whose mode changes before a view draws it is not managed when drawn, and nothing is said"
  (let ([c (files:visit (path "c.fk"))])
    (modes:set-major-mode modes:fundamental c)
    (lsp-test/servers:said!)
    (layout:switch-to-buffer c)
    (a-while)
    (check-equal? '(#f ()) (list (lsp:managed? c) (lsp-test/servers:said!)))))

(test "a view that stops showing a buffer does not start the buffer's servers"
  (let ([d (files:visit (path "d.fk"))])
    (modes:set-major-mode modes:fundamental d)
    (layout:switch-to-buffer d)
    (test-user:settle)
    (layout:switch-to-buffer a)
    (modes:set-major-mode lsp-test/servers:fake-mode d)
    (a-while)
    (check (not (lsp:managed? d)))))

(test "lsp:ensure-now manages a buffer no view draws before it returns, and asks nothing when the buffer has connections"
  (let ([e (files:visit (path "e.fk"))])
    (buffers:with-buffer e (lsp:ensure-now))
    (check (lsp:managed? e))
    (buffers:with-buffer e (lsp:ensure-now))
    (test-user:settle)
    (check-equal? '(#f #t) (list (minibuffer:current-prompt) (lsp:managed? e)))))

(test "lsp:start manages a buffer no view draws at once"
  (let ([f (files:visit (path "f.fk"))])
    (check (not (lsp:managed? f)))
    (buffers:with-buffer f (lsp:start))
    (check (lsp:managed? f))))

(test "lsp:shutdown-all shuts down every connection"
  (lsp:shutdown-all)
  (check-equal? '() (lsp:connections)))
