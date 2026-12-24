#!tuna
(import (tuna) (test) (test-runner) (acp client) (acp-test))

(acp-test:use-fake!)

(test "no turn was cut off since"
  (test-runner:wait-until (lambda () (= 2 (length (acp/client:sessions)))))
  (for-each acp-test:idle (acp/client:sessions))
  (check-equal? '(#f #f) (map acp/client:session-last-stop (acp/client:sessions))))
