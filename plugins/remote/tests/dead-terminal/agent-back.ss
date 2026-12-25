#!tuna
(import (tuna) (test) (test-runner) (hooks) (buffers) (terminal) (agents) (terminal-agents) (terminal-agents-test) (remote-test) (remote-test shells))

(define changes '())
(hooks:add! agents:status-changed (lambda (a old new) (set! changes (cons new changes))))

(define (agent-of b) (let ([found (agents:in-buffer b)]) (and (pair? found) (car found))))

(test "an agent whose computer has not answered yet stays, says so to who ends it, and works on"
  (let ([a (terminal-agents-test:only-agent)] [t (buffers:find "*claude*")])
    (check-equal? '("Claude on box" #f) (list (agents:title a) (terminal:process t)))
    (check-equal? "Not done: box has not answered yet" (guard (c [#t (condition-message c)]) (agents:end a)))
    (test-runner:wait-until (lambda () (terminal:process t)))
    (terminal-agents-test:wait-for-told '(("Claude on box" "Claude on box" working "Working: make")))
    (check-equal? #f (memq #f changes))
    (terminal-agents-test:say! t (terminal-agents-test:state "done" '(app . "claude-code") '(msg . "All done")))
    (terminal-agents-test:wait-for-told '(("Claude on box" "Claude on box" finished "Finished: All done")))
    (terminal-agents-test:kill! t)))
