#!tuna
(plugin acp-test)
(import (tuna) (acp client) (jsonrpc) (processes) (hooks) (tables) (acp-test fake) (test-runner))

(define (use-fake! . environment)
  (tables:set! acp/client:agents 'fake
    (acp/client:agent "Fake" (acp-test/fake:command) [environment environment])))

(define (describe item)
  (cond
    [(acp/client:user-message? item) (list 'user (acp/client:user-message-text item))]
    [(acp/client:reply? item) (list 'reply (acp/client:reply-text item))]
    [(acp/client:thought? item) (list 'thought (acp/client:thought-text item))]
    [(acp/client:tool-call? item) (list 'tool (acp/client:tool-call-id item) (acp/client:tool-call-status item))]
    [(acp/client:subagent-call? item) (list 'subagent (acp/client:subagent-call-title item) (acp/client:subagent-call-status item))]
    [(acp/client:notice? item) (list 'notice (acp/client:notice-level item) (acp/client:notice-text item))]
    [else item]))

(define (transcript s) (map describe (acp/client:session-transcript s)))

(define (activity-is? s activity) (lambda () (eq? (acp/client:session-activity s) activity)))

(define (idle s) (test-runner:wait-until (activity-is? s 'idle)))

(define (started directory)
  (let ([s (acp/client:start 'fake directory)])
    (idle s)
    s))

;; What is told to the agent and waits for its answer pauses the task that
;; tells it, so a test tells it in a task of its own when it must act
;; meanwhile. A refusal is the task's value, as a task that ends by a
;; raise is reported.
(define (in-task thunk)
  (spawn-task
    (lambda (restore)
      (guard (c [(acp/client:refused? c) (list 'refused (condition-message c))])
        (thunk)))))

(define (outcome t) (test-runner:join t))

(define (turn! s text)
  (acp/client:send! s text)
  (test-runner:wait-until (lambda () (not (eq? (acp/client:session-activity s) 'idle))))
  (idle s))

(define (permission s tool-id)
  (test-runner:wait-until
    (lambda () (find (lambda (p) (equal? tool-id (acp/client:tool-call-id (acp/client:permission-tool-call p)))) (acp/client:session-questions s))))
  (find (lambda (p) (equal? tool-id (acp/client:tool-call-id (acp/client:permission-tool-call p)))) (acp/client:session-questions s)))

(define (option-of p kind)
  (find (lambda (o) (eq? (acp/client:permission-option-kind o) kind)) (acp/client:permission-options p)))

(define (agent-pid s) (processes:pid (jsonrpc:connection-process (acp/client:session-connection s))))

(define (child-pids s)
  (map cdr (filter (lambda (child) (equal? (car child) (acp/client:session-id s))) (acp-test/fake:children (agent-pid s)))))
