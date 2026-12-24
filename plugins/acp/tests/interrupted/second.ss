#!tuna
(import (tuna) (test) (test-runner) (acp client) (acp-test))

(acp-test:use-fake!)

(test "the session whose turn Tuna's end cut off says so, and when this Tuna found it"
  (test-runner:wait-until (lambda () (= 2 (length (acp/client:sessions)))))
  (for-each acp-test:idle (acp/client:sessions))
  (check-equal? (list #f (acp/client:stop interrupted)) (map acp/client:session-last-stop (acp/client:sessions)))
  (check-equal? '(#f #t) (map (lambda (s) (time? (acp/client:session-stopped-at s))) (acp/client:sessions))))
