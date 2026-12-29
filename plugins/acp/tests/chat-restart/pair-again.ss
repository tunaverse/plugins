#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (views) (chat) (chat conversation) (acp client) (acp) (acp-test) (acp-test chat))

(define left (call-with-input-file "left" read))

(define (shown window)
  (let* ([b (views:buffer (views:find (car window)))] [s (and b (chat/conversation:conversation-of b))])
    (and s (acp/client:session-id s))))

(test "each window shows its own chat again, and the one scrolled back the lines it showed"
  (test-runner:wait-until (lambda () (= 2 (length (acp/client:sessions)))))
  (for-each acp-test:idle (acp/client:sessions))
  (test-user:settle)
  (let ([first (car left)] [second (cadr left)])
    (test-runner:wait-until (lambda () (and (shown first) (shown second))))
    (test-user:settle)
    (check-equal? (list (cdr first) (cdr second)) (list (shown first) (shown second)))
    (let* ([view (views:find (car first))] [doc (buffers:document (views:buffer view))] [n (document:line doc (views:edges-start (views:edges view #f)))])
      (check-equal? (caddr left) (list n (buffers:text-between doc (document:line-start doc n) (document:line-start doc (+ n 3))))))))
