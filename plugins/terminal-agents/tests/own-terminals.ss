#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (hooks) (buffers) (layout) (views) (processes) (terminal) (agents) (terminal-agents) (terminal-agents-test))

(define state terminal-agents-test:state)
(define say! terminal-agents-test:say!)
(define wait-for-agents terminal-agents-test:wait-for-agents)

(define messages '())

(options:set! ask:message-writer (lambda (text) (set! messages (cons text messages))))

(define (started name)
  (terminal-agents-test:start-afresh!)
  (set! messages '())
  (terminal:start (list (string-append terminal-agents-test:bin "/" name))))

(test "an agent that is its terminal's own program and is killed stays without its terminal, says how it ended, and leaves once opened"
  (let ([t (started "claude")])
    (say! t (state "working" '(app . "claude-code")) "\\033]2;Fix it\\a")
    (wait-for-agents '(("Fix it" working)))
    (terminal-agents-test:take-changes!)
    (processes:signal! (terminal:process t) (processes:signal kill))
    (wait-for-agents '(("Fix it" failed)))
    (check-equal? #f (buffers:live? t))
    (check-equal? '(("Fix it" working failed)) (terminal-agents-test:take-changes!))
    (let ([a (terminal-agents-test:only-agent)] [shown (views:buffer (layout:selected-view))])
      (check-equal? '(#f #t) (list (agents:buffer a) (agents:needs-you? a)))
      (agents:open a)
      (check-equal? '("Fix it: Failed: ended by signal 9") messages)
      (check (eq? shown (views:buffer (layout:selected-view)))))
    (check-equal? '() (agents:all))))

(test "one that finishes as it ends stays until it is looked at; one that exits with a code has failed"
  (let ([t (started "claude")])
    (say! t (state "working" '(app . "claude-code")))
    (wait-for-agents '(("Claude" working)))
    (say! t (state "done" '(app . "claude-code") '(msg . "All done")))
    (say! t "exit 0")
    (terminal-agents-test:wait-for-told '(("Claude" "Claude" finished "Finished: All done"))))
  (let ([t (started "claude")])
    (say! t "exit 3")
    (terminal-agents-test:wait-for-told '(("Claude" "Claude" failed "Failed: exited with code 3")))))

(test "a terminal kept after its program is what agents:open shows"
  (let ([t (started "claude")])
    (options:set! terminal:kill-buffer-on-exit? #f)
    (say! t (state "working" '(app . "claude-code")))
    (wait-for-agents '(("Claude" working)))
    (say! t "exit 3")
    (wait-for-agents '(("Claude" failed)))
    (agents:open (terminal-agents-test:only-agent))
    (check (eq? t (views:buffer (layout:selected-view))))
    (check-equal? '(() ()) (list (agents:all) messages))
    (options:unset! terminal:kill-buffer-on-exit?)))

(test "agents:end ends it, asking while it works, and it leaves without a word"
  (let ([t (started "claude")] [asked '()])
    (say! t (state "working" '(app . "claude-code")))
    (wait-for-agents '(("Claude" working)))
    (terminal-agents-test:take-changes!)
    (options:set! ask:y-or-n-reader (lambda (question) (set! asked (cons question asked)) #t))
    (agents:end (terminal-agents-test:only-agent))
    (wait-for-agents '())
    (options:unset! ask:y-or-n-reader)
    (check-equal? '(("Claude is working; end it? ") (("Claude" working #f))) (list asked (terminal-agents-test:take-changes!)))
    (check-equal? #f (buffers:live? t))))

(test "the marks an agent writes itself start and end nothing"
  (let ([t (started "claude")])
    (say! t (state "working" '(app . "claude-code")))
    (wait-for-agents '(("Claude" working)))
    (say! t "\\033]133;D;1\\a\\033]133;A\\a\\033]133;C;cmdline_url=pi\\a" (state "idle" '(app . "claude-code")) "\\033]2;Still here\\a")
    (wait-for-agents '(("Still here" idle)))))

(test "agents whose windows alone tell them apart have their numbers"
  (started "claude")
  (terminal:start (list (string-append terminal-agents-test:bin "/claude")))
  (wait-for-agents '(("Claude" unknown) ("Claude 2" unknown))))

(test "agents:start-choices has each agent whose program is found, once, and starts it in a terminal of its own in the folder"
  (terminal-agents-test:start-afresh!)
  (let* ([choices (agents:start-choices (string-append (getenv "HOME") "/"))] [names (map car choices)])
    (for-each (lambda (name) (check-equal? 1 (length (filter (lambda (n) (string=? n name)) names))))
              '("Claude in a terminal" "Codex in a terminal" "Gemini in a terminal" "Pi in a terminal"))
    (check-equal? #f (member "Aider in a terminal" (if (processes:program-path "aider") '() names)))
    ((cdr (assoc "Pi in a terminal" choices)))
    (wait-for-agents '(("Pi" unknown)))
    (check-equal? (list (agents:buffer (terminal-agents-test:only-agent)) (string-append (getenv "HOME") "/"))
                  (list (views:buffer (layout:selected-view)) (agents:folder (terminal-agents-test:only-agent))))))

(terminal-agents-test:start-afresh!)
