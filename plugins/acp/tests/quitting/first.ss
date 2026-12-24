#!tuna
(import (test) (test-runner) (acp client) (acp-test) (acp-test fake))

(acp-test:use-fake!)

(define s (acp-test:started (getenv "HOME")))

(acp-test:turn! s "(say \"m1\" \"Kept\")")

(acp/client:set-config-option! s (acp/client:session-model s) "haiku")

(acp/client:send! s "(gate \"never\")")

;; The quit must find the turn running, so the agent has written the prompt
;; to the session before this file ends.
(test-runner:wait-until
  (lambda () (= 3 (length (acp-test/fake:history (acp/client:session-id s))))))
