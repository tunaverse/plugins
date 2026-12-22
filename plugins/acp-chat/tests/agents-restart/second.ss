(import (tuna) (hooks) (agents))

(define told '())

(hooks:add! agents:status-changed (lambda (a old new) (set! told (cons (list (agents:title a) old new) told))))

(import (test) (test-runner) (test-user) (chat) (acp) (acp-chat) (acp-test) (acp-chat-test))

(define (states)
  (list-sort (lambda (a b) (string<? (car a) (car b)))
    (map (lambda (a) (list (agents:title a) (agents:status a) (agents:description a))) (agents:all))))

(define cut "Failed: Tuna ended in the middle of its turn")

(test "a turn that Tuna's end cut off, one that waited for an answer too, has failed; the other chats are as they were"
  (test-runner:wait-for-value `(("Asking" failed ,cut) ("Seen" idle "Idle: Done") ("Unseen" finished "Finished: Done") ("Working" failed ,cut))
    states)
  (for-each acp-test:idle (acp:sessions))
  (test-user:settle))

(test "each failure is told once, and nothing of the others"
  (check-equal? '(("Asking" waiting failed) ("Working" working failed))
    (list-sort (lambda (a b) (string<? (car a) (car b))) told)))

(for-each agents:mark-seen! (filter (lambda (a) (string=? "Asking" (agents:title a))) (agents:all)))
