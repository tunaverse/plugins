#!tuna
(import (tuna) (test) (test-runner) (buffers) (terminal) (terminal-test) (terminal-test reporting) (terminal-test told))

(test "after a SIGKILL every terminal has what was saved, with its times"
  (terminal-test/told:check-restored!))

(test "what a program told after the last save, which the holder replays, is told again, and the hook says so"
  (let ([changed (terminal-test:running "changed")] [unsaved (terminal-test:running "unsaved")] [shell (terminal-test:running "unsaved shell")])
    (terminal-test/reporting:wait-for-states changed '(("b" . working) (#f . blocked)))
    (terminal-test/reporting:wait-for-states unsaved '((#f . error)))
    (test-runner:wait-for-value "sleep 600" (lambda () (terminal:command shell)))
    (check-equal? '(#t "late") (list (terminal:tells-commands? shell) (terminal:title unsaved)))
    (check-equal? "sh -c 'stty raw -echo; printf ready; exec cat'" (terminal:command unsaved))
    (test-runner:wait-for-batch)
    (for-each (lambda (name) (check (member name (getprop 'restart 'changed '())))) '("changed" "unsaved"))
    (terminal-test/reporting:say! changed (terminal-test/reporting:state "clear"))
    (check-equal? '() (terminal:reports changed))))
