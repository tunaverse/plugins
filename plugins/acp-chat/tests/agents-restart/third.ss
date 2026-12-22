(import (tuna) (hooks) (agents))

(define told '())

(hooks:add! agents:status-changed (lambda (a old new) (set! told (cons new told))))

(import (test) (test-runner) (test-user) (acp) (acp-chat) (acp-test) (acp-chat-test))

(test "the start after that finds the same, a failure you have seen included, and tells nothing"
  (test-runner:wait-for-value '(("Asking" idle) ("Delegated" idle) ("Reviewed" finished) ("Seen" idle) ("Unseen" finished) ("Working" failed))
    (lambda ()
      (list-sort (lambda (a b) (string<? (car a) (car b)))
        (map (lambda (a) (list (agents:title a) (agents:status a))) (agents:all)))))
  (for-each acp-test:idle (acp:sessions))
  (test-user:settle)
  (check-equal? '() told))
