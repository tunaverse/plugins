#!tuna
(import (tuna) (test) (test-runner) (test-user) (agents) (agents launchers) (automations) (automations prompt) (automations runs) (buffers) (document) (views) (layout)
        (hooks) (chat conversation) (pi) (pi client) (test-pi) (processes-test holding))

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

(define (last-run id) (automations/runs:last-of id))

(define (fake chat) (test-pi:fake (pi/client:chat-process chat)))

(define reasoning-model '(("id" . "deep/one") ("name" . "Deep One") ("provider" . "fake") ("contextWindow" . 1000) ("reasoning" . #t)))

;; A Pi with a model more, which it goes over to, and that takes the
;; nearest level it has for one it lacks, as a real one does.
(define (with-models! f)
  (test-pi:answer! f "get_available_models"
    (lambda (r) (list (cons "models" (vector (cdr (assoc "model" (test-pi:state f))) reasoning-model)))))
  (test-pi:answer! f "get_available_thinking_levels" (lambda (r) '(("levels" . #("off" "high")))))
  (test-pi:answer! f "set_model"
    (lambda (r)
      (cond
        [(equal? "deep/one" (cdr (assoc "modelId" r)))
         (test-pi:set-state! f (list (cons "model" reasoning-model)))
         reasoning-model]
        [else 'unknown])))
  (test-pi:answer! f "set_thinking_level"
    (lambda (r)
      (test-pi:set-state! f (cons (cons "thinkingLevel" (if (equal? "high" (cdr (assoc "level" r))) "high" "off")) (remp (lambda (p) (equal? "thinkingLevel" (car p))) (test-pi:state f))))
      'none)))

(hooks:add! test-pi:fake-started with-models!)

(define (start! id)
  (automations:run-now! id)
  (test-runner:wait-until (lambda () (pair? (pi/client:chats))))
  (car (pi/client:chats)))

(define (run! id)
  (let ([chat (start! id)])
    (test-runner:wait-until (lambda () (test-pi:last-request (fake chat) "prompt")))
    (test-pi:say! (fake chat) (test-pi:event "agent_start")
      (test-pi:event "message_start" (cons "message" (test-pi:user-message (cdr (assoc "message" (test-pi:last-request (fake chat) "prompt")))))))
    (test-runner:wait-until (lambda () (pi/client:chat-working? chat)))
    chat))

(define (stamp)
  (let ([d (current-date 0)])
    (format "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0d.~3,'0dZ" (date-year d) (date-month d) (date-day d) (date-hour d)
      (date-minute d) (date-second d) (div (date-nanosecond d) 1000000))))

(define (turn! chat stop . blocks)
  (let ([message (apply test-pi:assistant-message stop blocks)])
    (test-pi:append-entry! (fake chat)
      (map (lambda (field) (if (equal? (car field) "timestamp") (cons "timestamp" (stamp)) field)) (test-pi:entry "a1" #f message)))
    (test-pi:say! (fake chat)
      (test-pi:event "message_start" (cons "message" message))
      (test-pi:event "message_end" (cons "message" message))
      (test-pi:event "agent_settled"))))

(define (finish! id chat)
  (turn! chat "stop" (test-pi:text-block "Nothing new."))
  (status-becomes id 'finished))

(define (add text . settings)
  (automations:add! "Mail summary" "daily 9:00" (cons* 'prompt text (folder) '(agent pi) settings)))

(define (in-list) (filter (lambda (a) (string=? "Mail summary" (agents:title a))) (agents:all)))

(define (ended?) (null? (pi/client:chats)))

(define (elsewhere!) (layout:switch-to-buffer (or (buffers:find "elsewhere") (buffers:make "elsewhere" ""))))

(define (clean!)
  (for-each pi/client:stop! (pi/client:chats))
  (for-each (lambda (a) (automations:remove! (automations:automation-id a))) (automations:all))
  (test-runner:wait-for-batch)
  (for-each agents:end (in-list))
  (layout:reset-layout)
  (elsewhere!))

(define (shown-text)
  (let ([doc (buffers:document (views:buffer (layout:selected-view)))]) (document:text doc 0 (document:length doc))))

(define (contains? text part)
  (let ([n (string-length part)])
    (let loop ([i 0]) (and (<= (+ i n) (string-length text)) (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))

(test "a prompt is a new chat that can only read, named for its automation, whose Pi ends with its run"
  (clean!)
  (let* ([id (add "Summarize my mail")] [chat (run! id)])
    (check-equal? (pi/client:access read-only) (pi/client:chat-access chat))
    (check (member "--no-mcp" (test-pi:arguments (fake chat))))
    (check-equal? (folder) (pi/client:chat-directory chat))
    (check-equal? "Mail summary" (pi/client:chat-session-name chat))
    (check-equal? #f (test-pi:last-request (fake chat) "set_model"))
    (check-equal? '(running) (statuses id))
    (finish! id chat)
    (test-runner:wait-until ended?)
    (test-runner:wait-for-value '("Finished: Nothing new.") (lambda () (map agents:description (in-list))))))

(test "opening a run that has ended starts Pi on its chat again, from the runs and from the agents list, still read-only"
  (for-each
    (lambda (open!)
      (clean!)
      (let* ([id (add "Summarize my mail")] [chat (run! id)])
        (finish! id chat)
        (test-runner:wait-until ended?)
        (open! id)
        (test-runner:wait-until (lambda () (pair? (pi/client:chats))))
        (let ([again (car (pi/client:chats))])
          (check-equal? (pi/client:chat-session-id chat) (pi/client:chat-session-id again))
          (check-equal? (pi/client:access read-only) (pi/client:chat-access again))
          (check (eq? (chat/conversation:buffer again) (views:buffer (layout:selected-view))))
          (test-runner:wait-for-batch)
          (check-equal? 1 (length (in-list))))))
    (list
      (lambda (id) (automations/prompt:show-chat! (automations/runs:run-data (last-run id))))
      (lambda (id) (agents:open (car (in-list)))))))

(test "a chat that you look at or have written in is yours, and goes on"
  (for-each
    (lambda (take!)
      (clean!)
      (let* ([id (add "Summarize my mail")] [chat (run! id)])
        (take! chat)
        (finish! id chat)
        (test-runner:wait-for-batch)
        (check-equal? (list chat) (pi/client:chats))))
    (list chat/conversation:show!
      (lambda (chat)
        (chat/conversation:show! chat)
        (test-user:settle)
        (test-user:type! "And then")
        (elsewhere!)))))

(test "one with full access has all of Pi's tools, and is marked in a list"
  (clean!)
  (let* ([id (add "Tidy up" '(access full))] [chat (run! id)])
    (check-equal? (pi/client:access full) (pi/client:chat-access chat))
    (check (not (member "--no-mcp" (test-pi:arguments (fake chat)))))
    (check-equal? "full access" (automations:action-mark (automations:find-automation id)))
    (pi/client:stop! chat)
    (status-becomes id 'stopped)))

(test "a run has the model and the thinking of its automation before its prompt is sent"
  (clean!)
  (let* ([id (add "Think" '(model "fake/deep/one") '(thinking "high"))] [chat (run! id)] [types (test-pi:request-types (fake chat))])
    (check-equal? '("deep/one" "high")
      (list (pi/client:model-id (pi/client:chat-model chat)) (pi/client:chat-thinking-level chat)))
    (check (memp (lambda (type) (string=? type "prompt")) (member "set_thinking_level" (member "set_model" types))))
    (finish! id chat)))

(test "a model that is gone or a level it lacks fails the run before its prompt is sent, and the whole error is where its chat would be"
  (for-each
    (lambda (settings error)
      (clean!)
      (let* ([id (apply add "Think" settings)] [chat #f])
        (test-runner:reports-during
          (lambda ()
            (let ([f (fake (start! id))])
              (status-becomes id 'failed)
              (test-runner:wait-until ended?)
              (check-equal? #f (test-pi:last-request f "prompt")))))
        (check (contains? (automations/runs:run-detail (last-run id)) error))
        (check-equal? (list (agents:status-name failed)) (map agents:status (in-list)))
        (for-each
          (lambda (open!)
            (elsewhere!)
            (open!)
            (check (contains? (shown-text) error))
            (check (contains? (shown-text) "Think"))
            (check (ended?)))
          (list (lambda () (agents:open (car (in-list)))) (lambda () (automations/prompt:show-chat! (automations/runs:run-data (last-run id))))))))
    '(((model "fake/gone")) ((model "fake/deep/one") (thinking "low")))
    '("no such entry" "fake/deep/one has no level of thinking \"low\"; it has off, high")))

(test "Pi's models and the levels of one are told without a chat, and its process ends"
  (clean!)
  (let* ([launcher (agents/launchers:launcher-of 'pi)] [task (spawn-task (lambda (restore) ((agents/launchers:launcher-offered launcher) (folder) "fake/deep/one")))]
         [offers (test-runner:join task)])
    (check-equal? '(("fake/fake-model" . "Fake Model") ("fake/deep/one" . "Deep One")) (agents/launchers:offers-models offers))
    (check-equal? "fake/fake-model" (agents/launchers:offers-model offers))
    (check-equal? '(("off" . "off") ("high" . "high")) (agents/launchers:offers-thinkings offers))
    (check-equal? '(() ()) (list (pi/client:chats) (agents:all)))))

(test "a question waits for the user, and a turn that fails is a failed run"
  (clean!)
  (let* ([id (add "Ask me")] [chat (run! id)])
    (test-pi:say! (fake chat)
      (test-pi:ui-request "q1" "confirm" (cons "title" "Go on?") (cons "message" "")))
    (status-becomes id 'needs-you)
    (check-equal? "Go on?" (automations/runs:run-detail (last-run id)))
    (pi/client:cancel! chat (car (pi/client:chat-dialogs chat)))
    (status-becomes id 'running)
    (turn! chat "error")
    (status-becomes id 'failed)
    (test-runner:wait-until ended?)))

(test "a run that is stopped stops its turn, and reads as stopped"
  (clean!)
  (let* ([id (add "Go on for ever")] [chat (run! id)])
    (automations:stop-run! (automations/runs:run-id (last-run id)))
    (check-equal? '(stopped) (statuses id))
    (test-runner:wait-until ended?)
    (check (test-pi:last-request (fake chat) "abort"))
    (check-equal? '(stopped) (statuses id))
    (check-equal? '() (filter (lambda (a) (eq? (agents:status a) (agents:status-name working))) (in-list)))))

(define (prompted! id)
  (let ([chat (start! id)])
    (test-runner:wait-until (lambda () (test-pi:last-request (fake chat) "prompt")))
    chat))

(test "a Pi that has the prompt and has not said that it works is stopped too"
  (clean!)
  (let* ([id (add "Go on for ever")] [chat (prompted! id)])
    (automations:stop-run! (automations/runs:run-id (last-run id)))
    (test-runner:wait-until ended?)
    (check-equal? '(stopped) (statuses id))))

(define (aborts chat) (length (filter (lambda (type) (string=? type "abort")) (test-pi:request-types (fake chat)))))

(test "in a chat that is yours a stop ends the turn, also one that has not begun, and no turn of yours"
  (clean!)
  (let* ([id (add "Go on for ever")] [chat (prompted! id)])
    (chat/conversation:show! chat)
    (automations:stop-run! (automations/runs:run-id (last-run id)))
    (test-runner:wait-for-value 1 (lambda () (aborts chat)))
    (test-pi:say! (fake chat) (test-pi:event "agent_start"))
    (test-runner:wait-for-value 2 (lambda () (aborts chat)))
    (turn! chat "aborted")
    (test-runner:wait-for-value #f (lambda () (pi/client:chat-working? chat)))
    (test-pi:say! (fake chat) (test-pi:event "agent_start"))
    (test-runner:wait-until (lambda () (pi/client:chat-working? chat)))
    (test-runner:wait-for-batch)
    (check-equal? 2 (aborts chat))
    (check-equal? (list chat) (pi/client:chats))
    (check-equal? '(stopped) (statuses id))))

(test "a Pi that does not answer a stop is ended"
  (clean!)
  (let* ([id (add "Go on for ever")] [chat (run! id)])
    (test-pi:hold! (fake chat) "abort")
    (automations:stop-run! (automations/runs:run-id (last-run id)))
    (test-runner:wait-until ended?)))

(test "add! says what is wrong with a prompt"
  (clean!)
  (for-each
    (lambda (prompt)
      (check (string? (violation (lambda () (automations:add! "x" "daily 9:00" (cons 'prompt prompt)))))))
    (list '() '("x") (list "x" (folder)) (list "" (folder) '(agent pi)) (list "x" "/no/such/folder" '(agent pi)) (list "x" (folder) '(agent nobody))
      (list "x" (folder) '(agent pi) '(access half)) (list "x" (folder) '(agent pi) '(model fake)) (list "x" (folder) '(agent pi) '(colour "red"))
      (list "x" (folder) '(agent pi) '(agent pi))))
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
