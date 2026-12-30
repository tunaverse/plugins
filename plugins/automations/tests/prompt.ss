#!tuna
(import (tuna) (test) (test-runner) (automations) (automations prompt) (automations runs) (pi client) (test-pi) (processes-test holding))

(define (violation thunk)
  (guard (c [(assertion-violation? c) (condition-message c)])
    (thunk)
    'accepted))

(define (folder) (getenv "HOME"))

(define (statuses id)
  (test-runner:wait-for-batch)
  (map automations/runs:run-status (automations/runs:of id)))

(define (status-becomes id status)
  (test-runner:wait-for-value (list status) (lambda () (statuses id))))

(define (fake chat) (test-pi:fake (pi/client:chat-process chat)))

(define (run! id)
  (automations:run-now! id)
  (test-runner:wait-until (lambda () (automations/runs:run-data (car (automations/runs:of id)))))
  (let ([chat (automations/prompt:run-chat (automations/runs:run-data (car (automations/runs:of id))))])
    (test-runner:wait-until (lambda () (test-pi:last-request (fake chat) "prompt")))
    (test-pi:say! (fake chat) (test-pi:event "agent_start"))
    (test-runner:wait-until (lambda () (pi/client:chat-working? chat)))
    chat))

(define (turn! chat stop . blocks)
  (let ([message (apply test-pi:assistant-message stop blocks)])
    (test-pi:say! (fake chat)
      (test-pi:event "message_start" (cons "message" message))
      (test-pi:event "message_end" (cons "message" message))
      (test-pi:event "agent_settled"))))

(define (add . prompt)
  (automations:add! "Mail summary" "daily 9:00" (cons 'prompt prompt)))

(test "a prompt is a new chat that can only read, named for its automation"
  (let* ([id (add "Summarize my mail" (folder))] [chat (run! id)])
    (check-equal? (pi/client:access read-only) (pi/client:chat-access chat))
    (check (member "--no-mcp" (test-pi:arguments (fake chat))))
    (check-equal? (folder) (pi/client:chat-directory chat))
    (check-equal? "Mail summary" (pi/client:chat-session-name chat))
    (check-equal? '(running) (statuses id))
    (turn! chat "stop" (test-pi:text-block "Nothing new."))
    (status-becomes id 'finished)
    (automations:remove! id)
    (check (memq chat (pi/client:chats)))
    (pi/client:stop! chat)))

(test "the chat of a run that was ended is opened again, still read-only"
  (let* ([id (add "Summarize my mail" (folder))] [chat (run! id)]
         [data (automations/runs:run-data (car (automations/runs:of id)))])
    (turn! chat "stop" (test-pi:text-block "Nothing new."))
    (status-becomes id 'finished)
    (pi/client:stop! chat)
    (let ([again (automations/prompt:run-chat data)])
      (check-equal? (pi/client:chat-session-id chat) (pi/client:chat-session-id again))
      (check-equal? (pi/client:access read-only) (pi/client:chat-access again))
      (pi/client:stop! again))
    (automations:remove! id)))

(test "one with full access has all of Pi's tools, and is marked in a list"
  (let* ([id (add "Tidy up" (folder) 'full)] [chat (run! id)])
    (check-equal? (pi/client:access full) (pi/client:chat-access chat))
    (check (not (member "--no-mcp" (test-pi:arguments (fake chat)))))
    (check-equal? "full access" (automations:action-mark (automations:find-automation id)))
    (pi/client:stop! chat)
    (status-becomes id 'failed)
    (automations:remove! id)))

(test "a question waits for the user, and a turn that fails is a failed run"
  (let* ([id (add "Ask me" (folder))] [chat (run! id)])
    (test-pi:say! (fake chat)
      (test-pi:ui-request "q1" "confirm" (cons "title" "Go on?") (cons "message" "")))
    (status-becomes id 'needs-you)
    (check-equal? "Go on?" (automations/runs:run-detail (car (automations/runs:of id))))
    (pi/client:cancel! chat (car (pi/client:chat-dialogs chat)))
    (status-becomes id 'running)
    (turn! chat "error")
    (status-becomes id 'failed)
    (pi/client:stop! chat)
    (automations:remove! id)))

(test "add! says what is wrong with a prompt"
  (for-each
    (lambda (prompt)
      (check (string? (violation (lambda () (apply add prompt))))))
    (list '() '("x") (list "" (folder)) (list "x" "/no/such/folder") (list "x" (folder) 'half)))
  (check-equal? '() (automations:all)))

(define (made-home name)
  (let ([home (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! home "prompt/init.ss")
    (let-values ([(status errors) (test-runner:run-file "prompt/first.ss" home)])
      (check-equal? 0 status)
      (check-equal? "" errors))
    home))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(test "a restart of Tuna in the middle of a run leaves it going when its Pi outlived Tuna"
  (let ([home (made-home "held")])
    (call-with-output-file (string-append home "/streaming") (lambda (p) (write #t p)))
    (passes "prompt/still-running.ss" home)))

(test "and interrupted when its Pi is gone"
  (let* ([home (made-home "ended")]
         [pi (call-with-input-file (string-append home "/pi-pid") read)]
         [holder (processes-test/holding:parent pi)])
    (processes-test/holding:kill! holder 9)
    (check (processes-test/holding:ended-within? (list pi holder) 3))
    (passes "prompt/cut-off.ss" home)))

(test "a run cut off before its prompt was sent is interrupted, and the prompt is not sent"
  (let ([home (string-append (getenv "HOME") "/unsent")])
    (test-runner:make-home! home "prompt/init.ss")
    (call-with-output-file (string-append home "/hold-name") (lambda (p) (write #t p)))
    (passes "prompt/unsent-first.ss" home)
    (passes "prompt/unsent.ss" home)))
