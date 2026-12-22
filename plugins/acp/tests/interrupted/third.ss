(import (tuna) (test) (test-runner) (acp) (acp-test))

(acp-test:use-fake!)

(test "no turn was cut off since"
  (test-runner:wait-until (lambda () (= 2 (length (acp:sessions)))))
  (for-each acp-test:idle (acp:sessions))
  (check-equal? '(#f #f) (map acp:session-last-stop (acp:sessions))))
