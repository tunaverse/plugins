#!tuna
(import (tuna) (test) (test-runner) (test-user) (top) (top-test) (system-processes) (machine) (processes) (sampler) (buffers) (views) (layout) (layout-split) (options) (echo-area) (minibuffer) (completion) (command-picker))
(import (only (procfs) make-procfs procfs-process-stat))

(define a (top-test:start-sleep!))
(define b (top-test:start-sleep!))

(define (alive? p) (and (procfs-process-stat (make-procfs) (processes:pid p)) #t))

(define (question) (let ([p (minibuffer:current-prompt)]) (and p (minibuffer:prompt-question p))))

(options:set! top:interval 1 top:sort 'pid)
(top-test:open!)

(define (reports keys)
  (map (lambda (c) (format "~a: ~a" (condition-who c) (condition-message c)))
       (test-runner:reports-during (lambda () (test-user:press! keys)))))

(test "with nothing selected, k and r say so and ask nothing"
  (check-equal? '("top:send-signal: no process is selected") (reports "k"))
  (check-equal? '("top:renice: no process is selected") (reports "r"))
  (check-equal? #f (question)))

(top-test:only-ours!)
(top-test:wait-for-pids (map processes:pid (list a b)))

(test "k names the process and offers the signals; C-g sends none"
  (test-user:click-element! (top-test:row-of a))
  (test-user:press! "k")
  (check-equal? (format "Send signal to ~a (sleep) (default TERM): " (processes:pid a)) (question))
  (test-user:press! "C-g")
  (check (alive? a)))

(test "RET sends TERM to the process that was selected, whatever is selected meanwhile"
  (test-user:press! "k RET")
  (check-equal? (format "Sent TERM to ~a (sleep)" (processes:pid a)) (top-test:message))
  (test-runner:wait-until (lambda () (not (alive? a))))
  (check (alive? b))
  (top-test:wait-for-pids (list (processes:pid b))))

;; The tests themselves may run at a nice value, which only rises.
(define (nice-of p) (system-processes:row-nice (system-processes:row (processes:pid p))))

(test "r asks a nice value and sets it; one the system refuses is told"
  (test-user:click-element! (top-test:row-of b))
  (test-user:press! "r")
  (check-equal? (format "New nice value of ~a (sleep), now ~a: " (processes:pid b) (nice-of b)) (question))
  (test-user:type! "19")
  (test-user:press! "RET")
  (check-equal? (format "Reniced ~a (sleep)" (processes:pid b)) (top-test:message))
  (top-test:wait-for-screen (lambda () (eqv? 19 (nice-of b))))
  (test-user:press! "r")
  (test-user:type! "-7")
  (test-user:press! "RET")
  (check-equal? (format "Renicing ~a (sleep) failed: setpriority failed: Permission denied" (processes:pid b)) (top-test:message)))

(test "a selected process whose section is hidden is not acted on, though its details are on"
  (test-user:press! "RET 5")
  (check-equal? '("top:send-signal: no process is selected" "top:renice: no process is selected") (append (reports "k") (reports "r")))
  (check-equal? #f (question))
  (test-user:press! "5 RET"))

;; A script's process has the script's name.
(define script (string-append (getenv "HOME") "/two\nlines"))
(call-with-output-file script (lambda (p) (format p "#!/bin/sh\nsleep ~a\n:\n" top-test:mark)))
(chmod script #o700)
(define two-lines (top-test:start! script))

(test "a name with a line break is on one line in a question"
  (test-user:press! "c /")
  (test-user:type! (format "~a two" (processes:pid two-lines)))
  (test-user:press! "RET")
  (top-test:wait-for-screen (lambda () (top-test:row-of two-lines)))
  (test-user:click-element! (top-test:row-of two-lines))
  (test-user:press! "k")
  (check-equal? (format "Send signal to ~a (two lines) (default TERM): " (processes:pid two-lines)) (question))
  (test-user:press! "C-g"))

(test "a process the filter hides is not acted on"
  (test-user:press! "/")
  (test-user:type! " nothing")
  (test-user:press! "RET")
  (check-equal? '() (top-test:shown-pids))
  (check-equal? '("top:send-signal: no process is selected") (reports "k")))
