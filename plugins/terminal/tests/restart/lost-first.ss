#!tuna
(import (tuna) (test-runner) (options) (terminal) (terminal-test) (terminal-test reporting) (terminal-test told) (processes-test holding))

(define shell (terminal:start #f))
(terminal-test:wait-for shell "$ ")
(define flood (string-append "\x1b;[H" (make-string 200 #\x) "\r\n"))
(define speaker (terminal-test/reporting:speaker "speaker"))
(terminal-test/reporting:say! speaker (terminal-test/reporting:state "working") (terminal-test/reporting:state "done" '(id . "a")))
(terminal:send! shell "sh -c 'until [ -e go ]; do sleep 0.02; done; seq 1 5000; sleep 600'\r")
(test-runner:wait-until (lambda () (terminal:command shell)))
(for-each terminal-test/told:wait-until-saved! (list shell speaker))
(terminal-test/told:wait-for-entries! 2)
;; What comes from here on is processed and not saved, and more than the
;; holders keep.
(options:set! terminal:save-interval 1000)
(call-with-output-file "go" (lambda (p) (put-string p "")))
(terminal-test:wait-for shell "\n5000")
(do ([i 0 (+ i 1)]) ((= i 100)) (terminal-test/reporting:say! speaker flood))
(processes-test/holding:kill-self!)
