#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (buffers) (layout) (views) (files) (processes) (terminal) (terminal-test) (agents) (terminal-agents) (terminal-agents-test) (test-remote))

(define state terminal-agents-test:state)
(define say! terminal-agents-test:say!)
(define wait-for-told terminal-agents-test:wait-for-told)

(define folder (test-remote:there (string-append (getenv "HOME") "/")))

(define (names) (map car (agents:start-choices folder)))

(test "the agents that can be started beside a file there are those that its computer has, and one says where it runs, asks, and is ended there"
  (check (member "Claude in a terminal on self" (names)))
  (check-equal? #f (member "Claude in a terminal" (names)))
  ((cdr (assoc "Claude in a terminal on self" (agents:start-choices folder))))
  (let ([t (views:buffer (layout:selected-view))])
    (check-equal? folder (buffers:with-buffer t (files:directory)))
    (wait-for-told '(("Claude on self" "Claude on self" unknown "Tells no state")))
    (say! t (state "blocked" '(app . "claude-code") '(msg . "Which?")))
    (wait-for-told '(("Claude on self" "Claude on self" waiting "Asks: Which?")))
    (say! t (state "working" '(app . "claude-code")) "\\033]2;Fix it\\a")
    (wait-for-told '(("Fix it" "Claude on self" working "Working")))
    (options:set! ask:y-or-n-reader (lambda (question) #t))
    (agents:end (terminal-agents-test:only-agent))
    (options:unset! ask:y-or-n-reader)
    (wait-for-told '())))

(test "an agent in a shell there is found by the shell's marks, and ended by a signal to the group in front"
  (putenv "SHELL" (processes:program-path "bash"))
  (terminal-test:require-integrated-bash!)
  (call-with-output-file (string-append (getenv "HOME") "/.bashrc") (lambda (p) (put-string p "PS1='$ '\n")))
  (let ([t (terminal:start #f (processes:options [directory folder]))])
    (terminal-test:wait-for t "$ ")
    (terminal:send! t (terminal-agents-test:start-line "claude" (state "working" '(app . "claude-code"))))
    (wait-for-told '(("Claude on self" "Claude on self" working "Working")))
    (options:set! ask:y-or-n-reader (lambda (question) #t))
    (agents:end (terminal-agents-test:only-agent))
    (options:unset! ask:y-or-n-reader)
    (wait-for-told '())
    (terminal-agents-test:at-prompt! t)
    (check (buffers:live? t))
    (terminal-agents-test:kill! t)))
