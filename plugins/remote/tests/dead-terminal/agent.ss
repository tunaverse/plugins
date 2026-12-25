#!tuna
(import (tuna) (test-runner) (timers) (terminal) (terminal-test) (agents) (terminal-agents) (terminal-agents-test) (remote-test) (remote-test typing) (remote-test shells))

(define t (remote-test/typing:start (list (string-append terminal-agents-test:bin "/claude") (string-append (terminal-agents-test:state "working" '(app . "claude-code") '(msg . "make")) "at work\\n"))))
(terminal-test:wait-for t "at work")
(terminal-agents-test:wait-for-told '(("Claude on box" "Claude on box" working "Working: make")))
;; For what is known of the agent to be saved.
(timers:sleep 1)
(remote-test/shells:save-and-die! t "at work")
