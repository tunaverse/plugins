#!tuna
(import (test) (acp client) (acp-test) (acp-test fake))

(acp-test:use-fake!)

(test "a session closed before the restart is loaded with the configuration options set in it"
  (check-equal? '() (acp/client:sessions))
  (let ([s (acp/client:start 'fake (getenv "HOME") (call-with-input-file (string-append (getenv "HOME") "/closed-id") read))])
    (acp-test:idle s)
    (check-equal? "haiku" (acp/client:config-option-value (acp/client:session-model s)))
    (acp/client:close! s)))
