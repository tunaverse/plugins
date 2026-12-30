#!tuna
(import (tuna) (test) (test-runner) (processes) (pi client) (test-pi) (pi-test) (pi-test reopening) (processes-test holding))

(define limits '("--tools" "read,grep,find,ls" "--no-mcp"))

(define (contains? text part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length text))
           (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))

(define (limited? chat) (and (member "--no-mcp" (test-pi:arguments (pi-test:fake chat))) #t))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(define (made-home name)
  (let ([home (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! home "restart/init.ss")
    home))

(define (cut-off-mid-run name)
  (let ([home (made-home name)])
    (passes "access/first.ss" home)
    home))

(test "a chat started read-only has Pi's reading tools and no MCP, and one started as usual has neither flag"
  (let ([reading (pi-test:started (getenv "HOME") #f (pi/client:access read-only))]
        [usual (pi-test:started (getenv "HOME"))])
    (check-equal? limits (list-tail (test-pi:arguments (pi-test:fake reading)) (- (length (test-pi:arguments (pi-test:fake reading))) 3)))
    (check (not (limited? usual)))
    (check-equal? (list (pi/client:access read-only) (pi/client:access full))
                  (map pi/client:chat-access (list reading usual)))
    (pi/client:stop! reading)
    (pi/client:stop! usual)))

(test "a session that was read-only is read-only when it is opened again, and so is one its chat goes on to"
  (let* ([chat (pi-test:started (getenv "HOME") #f (pi/client:access read-only))] [first (pi/client:chat-session-id chat)])
    (test-pi:set-state! (pi-test:fake chat) '(("sessionId" . "gone-on-to")))
    (test-pi:say! (pi-test:fake chat) (test-pi:event "agent_settled"))
    (test-runner:wait-for-value "gone-on-to" (lambda () (pi/client:chat-session-id chat)))
    (pi/client:stop! chat)
    (for-each
      (lambda (id)
        (let ([again (pi-test:started (getenv "HOME") id)])
          (check (limited? again))
          (pi/client:stop! again)))
      (list first "gone-on-to"))))

(test "no chat with full access is given out as a read-only one"
  (let ([chat (pi-test:started (getenv "HOME") "usual-session")])
    (check-equal? '(refused "a chat with full access is open on this session")
                  (pi-test:refusal (lambda () (pi/client:start (getenv "HOME") "usual-session" (pi/client:access read-only)))))
    (pi/client:stop! chat)))

(test "a read-only chat is read-only after a restart of Tuna in the middle of its run, whether its Pi outlived Tuna"
  (let ([home (cut-off-mid-run "held")])
    (passes "access/reattached.ss" home)))

(test "or is started again"
  (let* ([home (cut-off-mid-run "ended")]
         [pi (call-with-input-file (string-append home "/pi-pid") read)]
         [holder (processes-test/holding:parent pi)])
    (processes-test/holding:kill! holder 9)
    (check (processes-test/holding:ended-within? (list pi holder) 3))
    (passes "access/relaunched.ss" home)))

(test "a saved chat whose access cannot be read is not started again with full access"
  (let* ([home (cut-off-mid-run "unreadable")]
         [pi (call-with-input-file (string-append home "/pi-pid") read)]
         [holder (processes-test/holding:parent pi)]
         [file (pi-test/reopening:saved-file home)])
    (processes-test/holding:kill! holder 9)
    (check (processes-test/holding:ended-within? (list pi holder) 3))
    (let ([entry (car (call-with-input-file file read))])
      (vector-set! entry 10 'something-else)
      (call-with-output-file file (lambda (p) (write (list entry) p)) 'truncate))
    (let-values ([(status errors) (test-runner:run-file "access/not-restored.ss" home)])
      (check-equal? 0 status)
      (check (contains? errors "fails its check")))))
