#!tuna
(import (tuna) (test-runner) (hooks) (tables) (lsp) (lsp-test servers))

(define port (lsp-test/servers:listen! "tcp" "127.0.0.1"))

(lsp-test/servers:configure! "tcp" '(capabilities ("textDocumentSync" . 2)))

(lsp:define-server listener (lsp:make-tcp-contact "127.0.0.1" port))

(tables:set! lsp:language-servers "fakelang" (list listener))

(hooks:add! lsp-test/servers:fake-mode-hook lsp:ensure)

(lsp-test/servers:write-file! (string-append lsp-test/servers:project "/a.fk") "one\n")

(lsp-test/servers:visit! (string-append lsp-test/servers:project "/a.fk"))

(lsp-test/servers:wait-for "tcp" "textDocument/didOpen")
