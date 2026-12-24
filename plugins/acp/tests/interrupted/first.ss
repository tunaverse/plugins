#!tuna
(import (tuna) (test-runner) (acp client) (acp-test) (acp-test fake))

(acp-test:use-fake!)

(define idle (acp-test:started (getenv "HOME")))

(define busy (acp-test:started (getenv "HOME")))

(acp-test:turn! idle "(say \"m1\" \"Done\")")
(acp/client:send! busy "(gate \"never\")")
(test-runner:wait-until (lambda () (= 1 (length (acp-test/fake:history (acp/client:session-id busy))))))
