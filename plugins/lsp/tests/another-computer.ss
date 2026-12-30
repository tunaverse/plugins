#!tuna
(import (tuna) (test) (test-runner) (test-remote) (hooks) (tables) (buffers) (files) (views) (lsp) (lsp-test servers))

(lsp:define-server alpha (lsp-test/servers:fake-command "alpha"))
(tables:set! lsp:language-servers "fakelang" (list alpha))
(hooks:add! lsp-test/servers:fake-mode-hook lsp:ensure)

(define here (string-append lsp-test/servers:project "/a.fk"))
(lsp-test/servers:write-file! here "one\n")

(test "a file on another computer gets no server of this one, by its mode, by a plugin or by lsp:start, which says why"
  (let ([b (lsp-test/servers:visit! (test-remote:there here))])
    (buffers:with-buffer b (lsp:ensure-now))
    (check-equal? #f (lsp:attach! b alpha))
    (check-equal? "Language servers for files on another computer are not supported yet"
      (guard (c [#t (condition-message c)]) (views:call-with-view (lsp-test/servers:view) lsp:start) #f))
    (check-equal? '(() ()) (list (lsp:buffer-connections b) (lsp:connections)))
    (check-equal? '() (lsp-test/servers:said!))
    (buffers:kill! b)))

(test "the same file here gets one"
  (let ([b (lsp-test/servers:visit! here)])
    (lsp-test/servers:wait-for "alpha" "textDocument/didOpen")
    (check-equal? (list alpha) (map lsp:connection-server (lsp:buffer-connections b)))))
