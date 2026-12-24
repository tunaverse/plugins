#!tuna
(import (tuna) (test) (test-user) (agent-list) (agent-list-test))

(agent-list-test:list!)
(agent-list-test:press! "S")
(check-equal? "every project" (test-user:element-text (car (agent-list-test:elements "agent-list-scope"))))
