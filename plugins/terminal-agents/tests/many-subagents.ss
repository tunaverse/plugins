#!tuna
(import (tuna) (test) (test-runner) (tables) (hooks) (buffers) (terminal) (terminal-test) (terminal-test reporting) (agents) (terminal-agents) (terminal-agents-test))

(define (child-reports state message)
  (map (lambda (i) (terminal-test/reporting:state state (cons 'id (format "run/~a" i)) '(app . "pi-subagents") (cons 'title (format "scout ~a" i)) (cons 'msg message)))
       (iota 250)))

(define output
  (apply string-append (terminal-test/reporting:state "working" '(app . "pi"))
    (append (child-reports "working" "one") (child-reports "working" "two") (child-reports "done" "three"))))

(define file (terminal-test:home-file "output"))

(call-with-output-file file (lambda (p) (put-string p output)))

(define (milliseconds time) (+ (* 1000. (time-second time)) (/ (time-nanosecond time) 1e6)))

(define told 0)

(hooks:add! agents:changed (lambda (a) (set! told (+ told 1))))

(define (cost name)
  (let ([t (terminal:start (list "sh" "-c" (format "printf ready; read x; cat ~a; sleep 600" file)) #f name)])
    (terminal-test:wait-for t "ready")
    (let ([before (current-time 'time-thread)])
      (terminal:send! t "\r")
      (test-runner:wait-until
        (lambda ()
          (let ([reports (terminal:reports t)])
            (and (= 251 (length reports)) (for-all (lambda (r) (or (not (terminal:report-id r)) (eq? 'done (terminal:report-state r)))) reports)))))
      (test-runner:wait-for-batch)
      (let ([after (current-time 'time-thread)])
        (terminal-agents-test:kill! t)
        (- (milliseconds after) (milliseconds before))))))

(define (cost-of-an-agent) (cost "agent"))

(define (cost-of-no-agent)
  (tables:remove! terminal-agents:programs "pi")
  (let ([ms (cost "no agent")])
    (tables:set! terminal-agents:programs "pi" (terminal-agents:program "Pi"))
    ms))

(test "250 subagents that each change three times at once cost less than 50 ms beyond the same output of a program that is no agent"
  (let* ([warm (list (cost-of-no-agent) (cost-of-an-agent))] [beyond (- (cost-of-an-agent) (cost-of-no-agent))])
    (check (< beyond 50))
    (check (< 0 told 30))))
