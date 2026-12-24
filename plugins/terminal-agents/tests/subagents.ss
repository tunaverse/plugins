#!tuna
(import (tuna) (test) (test-runner) (buffers) (terminal) (terminal-test reporting) (agents) (terminal-agents) (terminal-agents-test))

(define state terminal-agents-test:state)
(define say! terminal-agents-test:say!)
(define wait-for-told terminal-agents-test:wait-for-told)

(define (started name)
  (terminal-agents-test:start-afresh!)
  (terminal:start (list (string-append terminal-agents-test:bin "/" name))))

(define (tree a) (list (agents:title a) (agents:program a) (agents:description a) (map tree (agents:children a))))

(define (wait-for-tree expected)
  (test-runner:wait-for-value expected (lambda () (let ([a (terminal-agents-test:only-agent)]) (and a (tree a))))))

(test "Pi says done while its child works: the agent works until the child ends, and has then finished"
  (let ([t (started "pi")])
    (say! t (state "working" '(app . "pi"))
      (state "working" '(id . "subagents/a9") '(app . "pi-subagents") '(title . "scout") '(msg . "Running")))
    (wait-for-tree '("Pi" "Pi" "Working, with 1 subagent" (("scout" "pi-subagents" "Working: Running" ()))))
    (terminal-agents-test:take-changes!)
    (say! t (state "done" '(app . "pi")))
    (wait-for-tree '("Pi" "Pi" "1 subagent working" (("scout" "pi-subagents" "Working: Running" ()))))
    (say! t (state "blocked" '(id . "subagents/a9") '(app . "pi-subagents") '(title . "scout") '(kind . "question") '(msg . "Waiting for a reply")))
    (wait-for-tree '("Pi" "Pi" "scout asks: Waiting for a reply" (("scout" "pi-subagents" "Asks: Waiting for a reply" ()))))
    (say! t (state "error" '(id . "subagents/a9") '(app . "pi-subagents") '(title . "scout") '(msg . "Failed")))
    (wait-for-tree '("Pi" "Pi" "Finished, 1 subagent failed" (("scout" "pi-subagents" "Failed: Failed" ()))))
    (check-equal? '(("Pi" working waiting) ("Pi" waiting finished)) (terminal-agents-test:take-changes!))))

(test "Claude asks for its child through its own report, and clears a child that ended"
  (let ([t (started "claude")])
    (say! t (state "working" '(app . "claude-code") '(msg . "Testing child")) (state "working" '(id . "aaa") '(app . "claude-code") '(title . "Test child")))
    (wait-for-tree '("Claude" "Claude" "Working, with 1 subagent: Testing child" (("Test child" "Claude" "Working" ()))))
    (say! t (state "blocked" '(app . "claude-code") '(kind . "permission") '(msg . "approve Bash: ls")))
    (wait-for-tree '("Claude" "Claude" "Asks: approve Bash: ls" (("Test child" "Claude" "Working" ()))))
    (say! t (state "working" '(app . "claude-code")) (state "clear" '(id . "aaa")))
    (wait-for-tree '("Claude" "Claude" "Working" ()))))

(test "reports of a child alone, as Codex sends for the questions of its start, make the agent wait"
  (let ([t (started "codex")])
    (say! t (state "blocked" '(id . "startup") '(app . "codex") '(title . "Startup") '(kind . "permission") '(msg . "Trust this folder?")))
    (wait-for-tree '("Codex" "Codex" "Startup asks: Trust this folder?" (("Startup" "Codex" "Asks: Trust this folder?" ()))))
    (say! t (state "clear" '(id . "startup")) (state "idle" '(app . "codex")))
    (wait-for-tree '("Codex" "Codex" "Idle" ()))))

(test "a child stands under the nearest one its id names, and takes the program above it"
  (let ([t (started "claude")])
    (say! t (state "working" '(id . "a/b/c")) (state "working" '(id . "a") '(app . "helper")) (state "working" '(id . "ab")) (state "working" '(app . "claude-code")))
    (wait-for-tree '("Claude" "Claude" "Working, with 2 subagents"
                     (("a" "helper" "Working, with 1 subagent" (("c" "helper" "Working" ()))) ("ab" "Claude" "Working" ()))))))
