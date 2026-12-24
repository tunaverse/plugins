#!tuna
(import (tuna) (hooks) (agents))

(define told '())

(hooks:add! agents:status-changed (lambda (a old new) (set! told (cons (list (agents:title a) old new) told))))

(import (test) (test-runner) (test-user) (chat) (acp client) (acp) (acp-test) (acp-test chat))

(define (states)
  (list-sort (lambda (a b) (string<? (car a) (car b)))
    (map (lambda (a) (list (agents:title a) (agents:status a) (agents:description a))) (agents:all))))

(define cut "Failed: Tuna ended in the middle of its turn")

(test "a turn that Tuna's end cut off, one that waited for an answer too, has failed; the other chats are as they were"
  (test-runner:wait-for-value `(("Asking" failed ,cut) ("Delegated" idle "Idle: Handed on") ("Reviewed" finished "Finished: Handed on") ("Seen" idle "Idle: Done") ("Unseen" finished "Finished: Done") ("Working" failed ,cut))
    states)
  (for-each acp-test:idle (acp/client:sessions))
  (test-user:settle))

(test "each failure is told once, that nobody is known to work for one chat, and nothing of the others"
  (check-equal? '(("Asking" waiting failed) ("Delegated" working idle) ("Working" working failed))
    (list-sort (lambda (a b) (string<? (car a) (car b))) told)))

(test "a subagent whose end you have not seen is still told of, one whose work nothing is known of is not"
  (check-equal? '(("Reviewed" ("Review" finished)))
    (filter (lambda (e) (pair? (cdr e)))
      (map (lambda (a) (cons (agents:title a) (map (lambda (c) (list (agents:title c) (agents:status c))) (agents:children a)))) (agents:all)))))

(for-each agents:mark-seen! (filter (lambda (a) (string=? "Asking" (agents:title a))) (agents:all)))
