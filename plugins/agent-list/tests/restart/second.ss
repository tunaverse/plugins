#!tuna
(import (tuna) (test) (test-user) (agents) (agents-test) (options) (agent-list) (agent-list-test))

(define (scope-shown) (test-user:element-text (car (agent-list-test:elements "agent-list-scope"))))

(agent-list-test:list!)
(check-equal? (agents:project-name (agent-list-test:home-root)) (scope-shown))
(options:set! agent-list:scopes (list agent-list:every-agent))
(test-user:settle)
(check-equal? "every project" (scope-shown))
