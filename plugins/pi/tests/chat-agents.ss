#!tuna
(import (tuna) (test) (test-user) (test-runner) (agents) (ask) (hooks) (buffers) (layout) (pi client) (chat) (pi) (test-pi) (pi-test chat)
        (pi-test turns))

(define chat (pi-test/chat:shown-chat (getenv "HOME")))

(define f (pi-test/chat:fake chat))

(define (state-is expected) (pi-test/turns:wait-for-state expected chat))

(define (agent) (pi-test/turns:agent chat))

(define (reply stop text) (test-pi:assistant-message stop (test-pi:text-block text)))

(define statuses '())

(hooks:add! agents:status-changed (lambda (a old new) (set! statuses (cons new statuses))))

(define (take-statuses!) (let ([all (reverse statuses)]) (set! statuses '()) all))

(layout:switch-to-buffer (buffers:make "elsewhere" ""))

(test "a turn of Pi works, says which tool runs on what, and finishes with its reply's first line, in one step"
  (take-statuses!)
  (pi-test/turns:starts! f)
  (state-is '(working "Working"))
  (test-pi:say! f (test-pi:event "message_start" (cons "message" (test-pi:assistant-message "pending")))
    (test-pi:update `(("type" . "toolcall_end") ("contentIndex" . 0) ("toolCall" . ,(test-pi:tool-block "t1" "bash" '(("command" . "make test\nmake run"))))))
    (test-pi:event "tool_execution_start" '("toolCallId" . "t1") '("toolName" . "bash") '("args" . (("command" . "make test\nmake run")))))
  (state-is '(working "Working: bash: make test"))
  (test-pi:say! f (test-pi:event "compaction_start"))
  (state-is '(working "Working: Compacting its context"))
  (pi-test/turns:turn! f "a1" (reply "stop" "\nAll **pass**.\nMore"))
  (state-is '(finished "Finished: All pass."))
  (check-equal? '(working finished) (take-statuses!)))

(test "a failed turn has Pi's error, one cut at its greatest length failed too, and one you stopped is no news"
  (pi-test/turns:turn! f "a2"
    (append (test-pi:assistant-message "error") '(("errorMessage" . "529 overloaded"))))
  (state-is '(failed "Failed: 529 overloaded"))
  (pi-test/turns:turn! f "a3" (reply "length" "And so on"))
  (state-is '(failed "Failed: The reply reached its greatest length"))
  (agents:mark-seen! (agent))
  (pi-test/turns:turn! f "a4" (reply "aborted" "I was"))
  (state-is '(idle "Idle")))

(test "a turn that a tool ends has finished, with what Pi said beside the call"
  (pi-test/turns:turn! f "a4b"
    (test-pi:assistant-message "toolUse" (test-pi:text-block "Handing over") (test-pi:tool-block "t9" "hand_over" '())))
  (state-is '(finished "Finished: Handing over"))
  (agents:mark-seen! (agent)))

(test "an error Pi tries again after is no failure"
  (take-statuses!)
  (pi-test/turns:starts! f)
  (test-pi:append-entry! f (pi-test/turns:entry-now "a5" #f (test-pi:assistant-message "error")))
  (test-pi:say! f (test-pi:event "message_end" (cons "message" (test-pi:assistant-message "error"))) (test-pi:event "auto_retry_start"))
  (state-is '(working "Working: Trying again after an error"))
  (pi-test/turns:turn! f "a6" (reply "stop" "Fine"))
  (state-is '(finished "Finished: Fine"))
  (check-equal? '(working finished) (take-statuses!))
  (agents:mark-seen! (agent)))

(test "a question of an extension makes the chat wait, though Pi rests; its session's name is its title"
  (test-pi:say! f (test-pi:ui-request "q1" "confirm" '("title" . "Allow rm?") '("message" . "It deletes build/")))
  (state-is '(waiting "Asks: Allow rm? It deletes build/"))
  (check-equal? '("Yes" "No")
    (map (lambda (o) (ask:option-label o)) (let-values ([(q a) (agents:first-question (agent))]) (agents:question-answers q))))
  (pi/client:answer! chat (car (pi/client:chat-dialogs chat)) #t)
  (state-is '(idle "Idle: Fine"))
  (test-pi:say! f (test-pi:event "session_info_changed" '("name" . "Parser")))
  (test-runner:wait-for-value "Parser" (lambda () (agents:title (agent)))))

(define (below) (map (lambda (a) (list (agents:title a) (agents:program a) (agents:status a) (agents:detail a))) (agents:children (agent))))

(test "background subagents keep a chat whose turn is over working, and stand under it, their steps under them"
  (take-statuses!)
  (pi-test/turns:snapshot! f
    (pi-test/turns:run "r1" "scout, worker" "running" ",\"activity\":{\"currentTool\":\"bash\"},\"children\":["
      (pi-test/turns:run "step:0" "scout" "running" ",\"agent\":\"scout\"") ","
      (pi-test/turns:run "step:0" "worker" "queued") "]")
    (pi-test/turns:run "r2" "reviewer" "running" ",\"activity\":{\"state\":\"needs_attention\"}"))
  (pi-test/turns:turn! f "a7" (reply "stop" "Started two"))
  (state-is '(working "3 subagents working"))
  (test-user:settle)
  (check-equal? '(("scout, worker" "Subagent" working "bash") ("reviewer" "Subagent" working #f)) (below))
  (check-equal? '(("scout" "scout" #f) ("worker" "Subagent" "Queued"))
    (map (lambda (a) (list (agents:title a) (agents:program a) (agents:detail a))) (agents:children (car (agents:children (agent))))))
  (check-equal? #f (memq 'finished (take-statuses!))))

(test "once they end the chat has finished, and says that one failed; they stay when their snapshot goes, until you look"
  (pi-test/turns:snapshot! f (pi-test/turns:run "r1" "scout, worker" "complete") (pi-test/turns:run "r2" "reviewer" "failed"))
  (state-is '(finished "Finished, 1 subagent failed: Started two"))
  (test-pi:say! f (test-pi:ui-request "gone" "setWidget" '("widgetKey" . "subagent-async")))
  (test-user:settle)
  (test-runner:wait-until (lambda () (not (pi/client:chat-data chat "PI_SUBAGENT_ASYNC_JSON"))))
  (test-user:settle)
  (check-equal? '(finished "Finished, 1 subagent failed: Started two") (pi-test/turns:state chat))
  (check-equal? '(("scout, worker" finished) ("reviewer" failed)) (map (lambda (b) (list (car b) (caddr b))) (below)))
  (agents:mark-seen! (agent))
  (check-equal? '(("reviewer" failed)) (map (lambda (b) (list (car b) (caddr b))) (below)))
  ;; A subagent's failure stays until it is opened.
  (agents:mark-seen! (car (agents:children (agent))))
  (check-equal? '((idle "Idle: Started two") ()) (list (pi-test/turns:state chat) (below))))

(test "a snapshot of an unknown version, or malformed, gives no subagents and reports nothing"
  (define (told lines)
    (let ([reports (pi-test/chat:reports-during
                     (lambda ()
                       (test-pi:say! f (test-pi:ui-request "w" "setWidget" '("widgetKey" . "subagent-async") (cons "widgetLines" (vector lines)))
                         (test-pi:event "session_info_changed" (cons "name" lines)))
                       (test-runner:wait-until (lambda () (equal? lines (pi/client:chat-session-name chat))))
                       (test-user:settle)))])
      (list reports (below))))
  (define (snapshot version runs)
    (format "PI_SUBAGENT_ASYNC_JSON:{\"kind\":\"pi-subagents.async-status-snapshot\",\"version\":~a,\"runs\":~a}" version runs))
  (for-each
    (lambda (line) (check-equal? '(() ()) (told line)))
    (list (snapshot 2 (format "[~a]" (pi-test/turns:run "r1" "scout" "running")))
          (snapshot 1 "{\"id\":\"r1\"}") (snapshot 1 "[7, null, {\"label\":\"no id\"}, []]") "PI_SUBAGENT_ASYNC_JSON:[1]" "PI_SUBAGENT_ASYNC_JSON:{}"))
  (check-equal? '(() (("Subagent" "Subagent" unknown #f)))
    (told (snapshot 1 "[{\"id\":\"r1\",\"label\":3,\"state\":\"dreaming\",\"startedAt\":\"x\",\"endedAt\":-1,\"activity\":[1],\"children\":4}]"))))

(test "a Pi that ends in the middle of a turn has failed, as the chat says"
  (pi-test/turns:starts! f)
  (state-is '(working "Working"))
  (test-pi:exit! f 3 "")
  (state-is '(failed "Failed: Pi exited with status 3.")))

(test "an old session opened is not marked, though it ended in an error"
  (test-pi:save-session! "old"
    (list (test-pi:entry "u1" #f (test-pi:user-message "Fix it")) (test-pi:entry "a1" "u1" (test-pi:assistant-message "error"))))
  (let ([old (pi/client:start (getenv "HOME") "old")])
    (pi-test/turns:wait-for-state '(idle "Idle: The model answered with an error") old)
    (check-equal? "Fix it" (agents:title (pi-test/turns:agent old)))))
