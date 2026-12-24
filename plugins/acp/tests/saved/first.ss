#!tuna
(import (test) (acp client) (acp-test))

(acp-test:use-fake!)

(define s (acp-test:started (getenv "HOME")))

(acp/client:set-config-option! s (acp/client:session-model s) "haiku")

(call-with-output-file (string-append (getenv "HOME") "/closed-id") (lambda (p) (write (acp/client:session-id s) p)))

(acp/client:close! s)
