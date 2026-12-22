(import (tuna) (test) (test-runner) (acp) (acp-test))

(acp-test:use-fake!)

(test "the session whose turn Tuna's end cut off says so, and when this Tuna found it"
  (test-runner:wait-until (lambda () (= 2 (length (acp:sessions)))))
  (for-each acp-test:idle (acp:sessions))
  (check-equal? (list #f (acp:stop interrupted)) (map acp:session-last-stop (acp:sessions)))
  (check-equal? '(#f #t) (map (lambda (s) (time? (acp:session-stopped-at s))) (acp:sessions))))
