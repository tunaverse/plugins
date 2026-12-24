#!tuna
(plugin (terminal-agents-test restarting))
(import (test) (test-runner) (saved) (buffers) (hooks) (processes) (terminal) (terminal-test) (terminal-test told) (agents) (terminal-agents-test))

(define state terminal-agents-test:state)

(define (title name) (string-append "\\033]2;" name "\\a"))

(define (%program name) (string-append terminal-agents-test:bin "/" name))

(define (own! name program . arguments) (terminal:start (cons (%program program) arguments) #f name))

(define (in-shell! name line)
  (let ([t (terminal:start #f #f name)])
    (terminal-test:wait-for t "$ ")
    (terminal:send! t line)
    t))

(define (claude name . pairs) (string-append (apply state (car pairs) '(app . "claude-code") (cdr pairs)) (title name)))

(define (%later file code) (format "until [ -e go ]; do sleep 0.02; done; ~a: >~a; " code file))

(define %meanwhile '("exits" "finishes" "is killed" "asks" "leaves" "goes"))

(define %steady '("asking" "aside" "done" "failed" "idle" "seen" "silent" "stopped" "working" "wrapped"))

(define (facts a)
  (list (agents:title a) (agents:program a) (agents:status a) (agents:description a) (agents:aside? a) (agents:folder a)
        (map agents:title (agents:children a))))

(define (titled title) (find (lambda (a) (string=? (agents:title a) title)) (agents:all)))

(define (facts-of titles) (map (lambda (title) (let ([a (titled title)]) (and a (facts a)))) titles))

(define (%wait-for-status! title status)
  (test-runner:wait-for-value status (lambda () (let ([a (titled title)]) (and a (agents:status a))))))

;; A kill of Tuna loses what is still on its way to the disk.
(define (%wait-until-saved! module written)
  (let ([file (string-append (getenv "HOME") "/.local/share/tuna/saved/" (saved:relative-file module '%kept))])
    (test-runner:wait-until
      (lambda ()
        (test-runner:wait-for-batch)
        (and (file-exists? file)
             (equal? (call-with-input-file file read) ((eval-in-module `(lambda () ,written) module))))))))

(define (start!)
  (in-shell! "1" (terminal-agents-test:start-line "claude" (claude "asking" "blocked" '(msg . "Which?") '(kind . "question"))))
  (own! "2" "claude" (claude "aside" "blocked" '(msg . "Allow it?")))
  (in-shell! "3" (terminal-agents-test:start-line "claude" (claude "done" "done" '(msg . "All done"))))
  (own! "4" "claude" (claude "failed" "error" '(msg . "No network")))
  (in-shell! "5" (terminal-agents-test:start-line "pi" (state "idle" '(app . "pi")) (title "π - idle")))
  (in-shell! "6" (terminal-agents-test:start-line "claude" (claude "seen" "done" '(msg . "All seen"))))
  (in-shell! "7" (terminal-agents-test:start-line "gemini" (title "silent")))
  (let ([t (in-shell! "8" (terminal-agents-test:start-line "claude" (claude "stopped" "working")))])
    (%wait-for-status! "stopped" (agents:status-name working))
    (terminal-agents-test:stop-job! t)
    (terminal:send! t (terminal-agents-test:start-line "claude"
                        (claude "working" "working" '(msg . "make")) (state "working" '(id . "a") '(title . "scout")))))
  (in-shell! "9" (terminal-agents-test:start-line "wrapper" (claude "wrapped" "working")))
  (own! "10" "claude" (claude "exits" "working") (%later "gone-1" "" ))
  (terminal:send! (buffers:find "10") "exit 3\r")
  (in-shell! "11" (string-append "claude '" (claude "finishes" "working") "' '"
                    (%later "gone-2" (string-append "printf \"%b\" \"" (claude "finishes" "done" '(msg . "In time")) "\"; ")) "exit 0'\r"))
  (in-shell! "12" (string-append "claude '" (claude "is killed" "working") "' '" (%later "gone-3" "") "kill -KILL $$'\r"))
  (own! "13" "claude" (claude "asks" "working")
    (%later "gone-4" (string-append "printf \"%b\" \"" (claude "asks" "blocked" '(msg . "Shall I?")) "\"; ")))
  (in-shell! "14" (string-append "claude '" (claude "leaves" "working") "' '" (%later "gone-5" "") "exit 0'\r"))
  (own! "15" "claude" (claude "goes" "working") (string-append (%later "gone-6" "") "exit 0"))
  (%wait-for-status! "seen" (agents:status-name finished))
  (agents:mark-seen! (titled "seen"))
  (%wait-for-status! "aside" (agents:status-name waiting))
  (agents:set-aside (titled "aside"))
  (test-runner:wait-for-value
    '(waiting waiting finished failed idle idle unknown stopped working working)
    (lambda () (map (lambda (title) (let ([a (titled title)]) (and a (agents:status a)))) %steady)))
  (for-each (lambda (title) (%wait-for-status! title (agents:status-name working))) %meanwhile)
  (for-each (lambda (n) (terminal-test/told:wait-until-saved! (buffers:find (number->string (+ n 1))))) (iota 15))
  (terminal-test/told:wait-for-entries! 15)
  (%wait-until-saved! '(agents) '((%kept-with files:portable-path) (%kept)))
  (%wait-until-saved! '(terminal-agents) '(%kept))
  (call-with-output-file "steady" (lambda (p) (write (facts-of %steady) p))))

(define (note-pids!)
  (call-with-output-file "pids" (lambda (p) (write (map processes:pid (processes:all)) p))))

(define (check-restored!)
  (let ([steady (call-with-input-file "steady" read)])
    (for-each (lambda (title facts) (test-runner:wait-for-value (list facts) (lambda () (facts-of (list title))))) %steady steady))
  (test-runner:wait-for-value
    '((failed "Failed: exited with code 3") (finished "Finished: In time") (failed "Failed: exited with code 137") (waiting "Asks: Shall I?") #f #f)
    (lambda () (map (lambda (title) (let ([a (titled title)]) (and a (list (agents:status a) (agents:description a))))) %meanwhile)))
  ;; An agent not taken back yet is missing as one that left is, so only
  ;; the news of each tells that all have come.
  (let ([expected '(("asks" working waiting) ("exits" working failed) ("finishes" working finished) ("goes" working #f) ("is killed" working failed) ("leaves" working #f))]
        [changes (lambda () (list-sort (lambda (a b) (string<? (car a) (car b))) (getprop 'restart 'changes '())))])
    (test-runner:wait-for-value expected changes)
    (test-runner:wait-for-batch)
    (check-equal? expected (changes)))
  (check-equal? 14 (length (agents:all)))
  (let ([t (buffers:find "8")])
    (terminal:send! t "exit 0\r")
    (terminal-agents-test:at-prompt! t)
    (terminal:send! t "fg\r")
    (terminal-agents-test:job-group t)
    (terminal-agents-test:say! t (state "done" '(app . "claude-code") '(msg . "Back")))
    (test-runner:wait-for-value '(("stopped" "Finished: Back"))
      (lambda () (map (lambda (a) (list (agents:title a) (agents:description a))) (agents:in-buffer t)))))
  (for-each (lambda (b) (when (terminal:terminal? b) (terminal-agents-test:kill! b))) (buffers:all)))
