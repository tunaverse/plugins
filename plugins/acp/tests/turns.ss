#!tuna
(import (tuna) (test) (test-runner) (hooks) (acp client) (acp-test) (acp-test fake))

(acp-test:use-fake!)

(define changes '())

(define activities '())

(define refusals '())

(hooks:add! acp/client:session-changed (lambda (s) (set! changes (cons s changes))))

(hooks:add! acp/client:activity-changed (lambda (s old new) (set! activities (cons (list old new) activities))))

(hooks:add! acp/client:prompt-refused (lambda (s text) (set! refusals (cons (list s text) refusals))))

(define (taken! box) (let ([all (reverse (car box))]) (set-car! box '()) all))

(define (activities!) (let ([all (reverse activities)]) (set! activities '()) all))

(define s (acp/client:start 'fake (getenv "HOME")))

(test "a session starts as starting and becomes idle once the agent has made it; acp/client:session-changed runs at the start and with the agent's answer"
  (check-equal? 'starting (acp/client:session-activity s))
  (check-equal? #f (acp/client:session-id s))
  (check (memq s (acp/client:sessions)))
  (acp-test:idle s)
  (check (string? (acp/client:session-id s)))
  (check-equal? '((starting idle)) (activities!))
  (check (>= (length (filter (lambda (x) (eq? x s)) changes)) 2))
  (check-equal? #f (acp/client:session-last-stop s))
  (check-equal? 'fake (acp/client:session-agent s))
  (check-equal? (getenv "HOME") (acp/client:session-directory s)))

(test "acp/client:session-changed runs once for each message that changes the session: the send, each chunk and the prompt's answer"
  ;; The agent names its commands after its answer to the start, which a
  ;; turn must not count.
  (test-runner:wait-until (lambda () (pair? (acp/client:session-commands s))))
  (set! changes '())
  (acp-test:turn! s "(say \"m1\" \"Hel\" \"lo\" \"!\")")
  (check-equal? 5 (length (filter (lambda (x) (eq? x s)) changes)))
  (check-equal? '((user "(say \"m1\" \"Hel\" \"lo\" \"!\")") (reply "Hello!")) (acp-test:transcript s)))

(test "acp/client:activity-changed gives the old and new activity: idle, working, waiting while a permission waits, working, idle"
  (activities!)
  (acp/client:send! s "(tool \"t1\" \"Edit notes.txt\" \"edit\") (ask \"t1\") (say \"m2\" \"Done\")")
  (let ([p (acp-test:permission s "t1")])
    (check-equal? 'waiting (acp/client:session-activity s))
    (acp/client:answer-permission! s p (acp-test:option-of p (acp/client:permission-kind allow-once))))
  (acp-test:idle s)
  (check-equal? '((idle working) (working waiting) (waiting working) (working idle)) (activities!)))

(test "a turn that ends normally leaves acp/client:session-last-stop end-turn, and when it ended"
  (let ([before (current-time 'time-utc)])
    (acp-test:turn! s "(say \"m3\" \"Fine\")")
    (check-equal? (acp/client:stop end-turn) (acp/client:session-last-stop s))
    (check (time<=? before (acp/client:session-stopped-at s)))
    (check (time<=? (acp/client:session-stopped-at s) (current-time 'time-utc)))))

(test "a turn ended by acp/client:cancel! leaves cancelled, a notice, and the texts waiting for the turn's end back"
  (acp/client:send! s "(say \"m4\" \"Wait\") (gate \"never\")")
  (test-runner:wait-until (lambda () (member '(reply "Wait") (acp-test:transcript s))))
  (acp/client:follow-up! s "later")
  (check-equal? '(() ("later")) (call-with-values (lambda () (acp/client:session-queue s)) list))
  (check-equal? '("later") (acp-test:outcome (acp-test:in-task (lambda () (acp/client:cancel! s)))))
  (check-equal? 'idle (acp/client:session-activity s))
  (check-equal? (acp/client:stop cancelled) (acp/client:session-last-stop s))
  (check-equal? '(notice info "Cancelled") (car (reverse (acp-test:transcript s))))
  (check-equal? '(() ()) (call-with-values (lambda () (acp/client:session-queue s)) list)))

(test "a prompt the agent answers with an error leaves error, a notice with its message, and runs acp/client:prompt-refused with the text"
  (set! refusals '())
  (acp-test:turn! s "(fail -32603 \"Internal error: overloaded\")")
  (check-equal? (acp/client:stop error) (acp/client:session-last-stop s))
  (check-equal? (list (list s "(fail -32603 \"Internal error: overloaded\")")) refusals)
  (check-equal? '(notice error "Internal error: overloaded") (car (reverse (acp-test:transcript s)))))

(test "acp/client:cancel! with no turn running raises acp/client:&refused"
  (check-equal? '(refused "Fake is not working") (acp-test:outcome (acp-test:in-task (lambda () (acp/client:cancel! s))))))

(test "an update of a kind acp does not know is ignored, reporting nothing"
  (check-equal? '()
    (test-runner:reports-during
      (lambda () (acp-test:turn! s "(unknown) (say \"m5\" \"After\")"))))
  (check-equal? '(reply "After") (car (reverse (acp-test:transcript s)))))

(test "acp/client:close! ends the session: exited, out of acp/client:sessions, acp/client:session-changed run, and the agent's program stopped as it held no other session"
  (let ([pid (acp-test:agent-pid s)])
    (set! changes '())
    (acp/client:close! s)
    (check-equal? 'exited (acp/client:session-activity s))
    (check (not (memq s (acp/client:sessions))))
    (check (memq s changes))
    (check (acp-test/fake:ended-within? (list pid) 2))
    (acp/client:close! s)))
