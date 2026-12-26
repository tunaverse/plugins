#!tuna
(import (tuna) (test) (test-user) (test-runner) (agents) (buffers) (document) (views) (json) (pi client) (chat) (chat conversation) (pi) (test-pi)
        (pi-test chat))

(define home (getenv "HOME"))

(define chat (pi-test/chat:shown-chat home))

(define f (pi-test/chat:fake chat))

(define (agent) (car (agents:in-buffer (chat/conversation:buffer chat))))

(define (below)
  (map (lambda (s) (list (agents:title s) (agents:status s) (agents:detail s))) (agents:children (agent))))

(define (texts class) (pi-test/chat:texts class))

(define (rows)
  (map (lambda (row) (list (test-user:element-attribute row "data-status") (test-user:element-text (car (test-user:elements row "chat-subagent-title")))))
       (pi-test/chat:elements "chat-subagent")))

(define (at-row! title)
  (let* ([b (chat/conversation:buffer chat)] [doc (buffers:document b)] [text (buffers:text-between doc 0 (document:length doc))]
         [n (string-length title)])
    (let find ([i 0])
      (if (string=? (substring text i (+ i n)) title)
          (views:set-point! (pi-test/chat:view) (document:position doc i (document:unit characters)))
          (find (+ i 1))))))

(define (result index agent . fields)
  (cons* (cons "index" index) (cons "agent" agent) fields))

(define (progress index agent status . fields)
  (cons* (cons "index" index) (cons "agent" agent) (cons "status" status) fields))

(define (details run . fields) (cons* (cons "mode" "parallel") (cons "runId" run) fields))

(define (call! id)
  (test-pi:say! f (test-pi:event "agent_start") (test-pi:event "message_start" (cons "message" (test-pi:assistant-message "pending")))
                (test-pi:update `(("type" . "toolcall_start") ("contentIndex" . 0) ("id" . ,id) ("toolName" . "subagent")))
                (test-pi:update `(("type" . "toolcall_end") ("contentIndex" . 0) ("toolCall" . ,(test-pi:tool-block id "subagent" '(("agent" . "scout"))))))
                (test-pi:event "tool_execution_start" (cons "toolCallId" id) '("toolName" . "subagent") '("args" . (("agent" . "scout"))))))

(define (update! id details)
  (test-pi:say! f (test-pi:event "tool_execution_update" (cons "toolCallId" id) '("toolName" . "subagent")
                    (cons "partialResult" (list '("content" . #()) (cons "details" details))))))

(define (end! id details)
  (test-pi:say! f (test-pi:event "tool_execution_end" (cons "toolCallId" id) '("toolName" . "subagent") '("isError" . #f)
                    (cons "result" (list '("content" . #()) (cons "details" details))))))

(define (settle!) (test-user:settle))

;; Where the parent's runs keep their sessions.
(define parent-file (string-append home "/sessions/parent.jsonl"))

(define runs (string-append home "/sessions/parent"))

(for-each mkdir (list (string-append home "/sessions") runs (string-append runs "/run-d")))

(test-pi:set-state! f (list (cons "sessionFile" parent-file)))
(test-pi:say! f (test-pi:event "agent_settled"))
(test-runner:wait-until (lambda () (equal? parent-file (pi/client:chat-session-file chat))))

(test "the subagents a call waits for stand under the chat as its background runs do, with what each does and how it ended"
  (call! "s1")
  (update! "s1" (details "run-a" (cons "progress" (vector (progress 0 "scout" "running" '("currentTool" . "read"))
                                                          (progress 1 "reviewer" "running")))))
  (test-runner:wait-for-value '(("scout" working "read") ("reviewer" working #f)) below)
  (settle!)
  (check-equal? '(("working" "scout") ("working" "reviewer")) (rows))
  (update! "s1" (details "run-a" (cons "progress" (vector (progress 0 "scout" "completed") (progress 1 "reviewer" "running")))))
  (end! "s1" (details "run-a"
               (cons "results" (vector (result 0 "scout" '("exitCode" . 0) '("finalOutput" . "## Three *faults*\n\nfound") '("task" . "Look at the parser"))
                                       (result 1 "reviewer" '("exitCode" . 1) '("error" . "No key"))))))
  (test-runner:wait-for-value '(("Look at the parser" finished "Three faults") ("reviewer" failed "No key")) below))

(test "a run told both by its call and by the snapshot is one"
  (call! "s2")
  (update! "s2" (details "run-b" (cons "progress" (vector (progress 0 "worker" "running")))))
  (test-pi:say! f (test-pi:ui-request "w" "setWidget" '("widgetKey" . "subagent-async")
                    (cons "widgetLines" (vector (string-append "PI_SUBAGENT_ASYNC_JSON:"
                      (json->string (list '("kind" . "pi-subagents.async-status-snapshot") '("version" . 1)
                                          (cons "runs" (vector (list '("id" . "run-b") '("label" . "worker in the background") '("state" . "running")))))))))))
  (test-runner:wait-until (lambda () (member "worker in the background" (map car (below)))))
  (check-equal? '() (filter (lambda (s) (equal? (car s) "worker")) (below)))
  (test-pi:say! f (test-pi:ui-request "w" "setWidget" '("widgetKey" . "subagent-async")))
  (test-runner:wait-for-value '("worker") (lambda () (map car (filter (lambda (s) (equal? (car s) "worker")) (below))))))

(test "details of another shape report nothing and add no subagent"
  (let* ([before (length (agents:children (agent)))]
         [reports (pi-test/chat:reports-during
                    (lambda ()
                      (call! "s3")
                      (for-each (lambda (details) (update! "s3" details))
                        (list 7 "no" (vector 1 2) '(("results" . 4) ("progress" . "x")) '(("results" . #(1 "a" #())) ("runId" . 12))
                              `(("progress" . ,(vector 'null '())) ("runId" . "../../etc"))
                              `(("results" . ,(vector '(("index" . "0") ("agent" . 4) ("exitCode" . "x") ("finalOutput" . 1) ("sessionFile" . 2)
                                                        ("progress" . (("status" . 3) ("recentTools" . 8) ("currentTool" . #()))))))
                                ("runId" . "odd"))))
                      (end! "s3" '(("mode" . "management") ("results" . #())))
                      (test-runner:wait-until
                        (lambda () (= (+ before 1) (length (agents:children (agent))))))
                      (settle!)))])
    (check-equal? '() reports)
    ;; The last, of which only the run can be told, is all of it.
    (check-equal? "Subagent" (car (car (reverse (below)))))))

(define (session-line type id parent . fields)
  (string-append (json->string (cons* (cons "type" type) (cons "id" id) (cons "parentId" (or parent 'null)) fields)) "\n"))

(define (message id parent m) (session-line "message" id parent (cons "message" m)))

(define child-file (string-append runs "/run-d/child.jsonl"))

(define (write-child! mode . lines)
  (call-with-port (open-file-output-port child-file (if (eq? mode 'new) (file-options no-fail) (file-options no-fail no-truncate append))
                    (buffer-mode block) (native-transcoder))
    (lambda (p) (for-each (lambda (line) (put-string p line)) lines))))

(write-child! 'new
  (string-append (json->string '(("type" . "session") ("version" . 3) ("id" . "child-session") ("cwd" . "/srv"))) "\n")
  (message "m1" #f (test-pi:user-message "Look at the parser"))
  (message "m2" "m1" (test-pi:assistant-message "toolUse" (test-pi:tool-block "c1" "bash" '(("command" . "ls")))))
  (message "m3" "m2" (test-pi:tool-result "c1" "bash" "parser.sls" #f))
  ;; The run is writing this one.
  "{\"type\":\"message\",\"id\":\"m4\"")

(test "a run whose session can be read opens as a chat that takes nothing, read again as the run reports"
  (call! "s4")
  (update! "s4" (details "run-d" (cons "results" (vector (result 0 "scout" (cons "sessionFile" child-file) (cons "progress" (progress 0 "scout" "running")))))))
  (test-runner:wait-until (lambda () (member '("working" "scout") (rows))))
  (settle!)
  (agents:open (car (reverse (agents:children (agent)))))
  (test-runner:wait-until (lambda () (equal? '("Look at the parser") (texts "chat-user-message"))))
  (let ([view (views:buffer (pi-test/chat:view))])
    (check-equal? "*pi subagent: scout*" (buffers:name view))
    (check (member "bash ls" (texts "chat-header")))
    (check-equal? '() (texts "chat-prompt"))
    (check-equal? (list (string-append "Subagent of " (buffers:name (chat/conversation:buffer chat)) " · Working Back")) (texts "chat-parent-line"))
    (check-equal? (list chat) (chat/conversation:chats-for #f))
    ;; The unfinished line ends, and another follows.
    (write-child! 'append ",\"parentId\":\"m3\",\"message\":" (json->string (test-pi:assistant-message "stop" (test-pi:text-block "No fault"))) "}\n")
    (update! "s4" (details "run-d" (cons "results" (vector (result 0 "scout" (cons "sessionFile" child-file) (cons "progress" (progress 0 "scout" "running" '("currentTool" . "grep"))))))))
    (test-runner:wait-until (lambda () (member "No fault" (texts "rich-text-paragraph"))))
    (test-user:press! "q")
    (settle!)
    (check (eq? (chat/conversation:buffer chat) (views:buffer (pi-test/chat:view))))))

(test "a run whose session cannot be read opens in the block to its task, last tools and output"
  (call! "s5")
  (end! "s5" (details "run-e" (cons "results" (vector (result 0 "planner" '("exitCode" . 0) '("task" . "Plan the fix") '("finalOutput" . "Two steps")
                                                                    (cons "progress" (progress 0 "planner" "completed"
                                                                                       (cons "recentTools" (vector '(("tool" . "read")) '(("tool" . "grep")))))))))))
  (test-runner:wait-until (lambda () (pair? (pi-test/chat:elements "chat-more-subagents"))))
  (settle!)
  ;; Past five rows, the finished ones wait behind the rest.
  (at-row! "1 more")
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (member '("finished" "Plan the fix") (rows))))
  (settle!)
  (at-row! "Plan the fix Finished")
  (test-user:press! "RET")
  (settle!)
  (check-equal? '("Task: Plan the fix" "" "Last tools: read, grep" "" "Two steps")
    (map test-user:element-text (test-user:elements (car (test-user:elements (car (pi-test/chat:elements "chat-subagents")) "chat-output")) "line"))))

(test "a run with no file told is read from where pi-subagents keeps it, if it is there"
  (let ([folder (string-append runs "/run-f")])
    (mkdir folder)
    (mkdir (string-append folder "/run-0"))
    (check-equal? #f (pi/client:run-session-file chat "../x" 0))
    (check-equal? (string-append folder "/run-0/session.jsonl") (pi/client:run-session-file chat "run-f" 0))
    (call-with-output-file (string-append folder "/run-0/session.jsonl")
      (lambda (p) (put-string p (message "f1" #f (test-pi:user-message "Scan the tree")))))
    (test-pi:say! f (test-pi:ui-request "w" "setWidget" '("widgetKey" . "subagent-async")
                      (cons "widgetLines" (vector (string-append "PI_SUBAGENT_ASYNC_JSON:"
                        (json->string (list '("kind" . "pi-subagents.async-status-snapshot") '("version" . 1)
                                            (cons "runs" (vector (list '("id" . "run-f") '("label" . "background scout") '("state" . "running")))))))))))
    (test-runner:wait-until (lambda () (member "background scout" (map car (below)))))
    (settle!)
    (agents:open (find (lambda (s) (equal? (agents:title s) "background scout")) (agents:children (agent))))
    (test-runner:wait-until (lambda () (equal? '("Scan the tree") (texts "chat-user-message"))))
    (check-equal? "*pi subagent: background scout*" (buffers:name (views:buffer (pi-test/chat:view))))))

(define (write-session! path . lines)
  (call-with-port (open-file-output-port path (file-options no-fail) (buffer-mode block) (native-transcoder))
    (lambda (p) (for-each (lambda (line) (put-string p line)) lines))))

(define (user id parent text) (message id parent (test-pi:user-message text)))

(define (said watched) (map pi/client:user-message-text (filter pi/client:user-message? (pi/client:chat-transcript watched))))

(define (child title) (find (lambda (s) (equal? (agents:title s) title)) (agents:children (agent))))

;; A call of its own that tells of one run whose session file is FILE.
(define (run-with! id agent file)
  (call! id)
  (update! id (details (string-append "of-" id)
                (cons "results" (vector (result 0 agent (cons "sessionFile" file) (cons "progress" (progress 0 agent "running")))))))
  (test-runner:wait-until (lambda () (child agent)))
  (settle!))

;; Whether opening AGENT shows its session as a chat of its own, rather
;; than what is known of it in the parent's block.
(define (opens-alone? agent)
  (chat/conversation:show! chat)
  (settle!)
  (agents:open (child agent))
  (settle!)
  (let ([alone? (not (eq? (chat/conversation:buffer chat) (views:buffer (pi-test/chat:view))))])
    (when alone? (test-user:press! "q"))
    (chat/conversation:show! chat)
    (settle!)
    alone?))

(test "a session file is read only under the folder of the parent's own session, with no link on the way"
  (let ([outside (string-append home "/private.jsonl")] [beside (string-append home "/sessions/other.jsonl")])
    (write-session! outside (user "p1" #f "Not yours"))
    (write-session! beside (user "p1" #f "Another session's"))
    (system (format "ln -s ~a ~a/link.jsonl" outside runs))
    (system (format "ln -s ~a ~a/way" home runs))
    (run-with! "r1" "outsider" outside)
    (run-with! "r2" "sibling" beside)
    (run-with! "r3" "linked" (string-append runs "/link.jsonl"))
    (run-with! "r4" "through" (string-append runs "/way/private.jsonl"))
    (run-with! "r5" "climber" (string-append runs "/../../private.jsonl"))
    (check-equal? '(#f #f #f #f #f) (map opens-alone? '("outsider" "sibling" "linked" "through" "climber")))
    (for-each (lambda (path) (check-equal? #f (pi/client:run-chat chat path)))
      (list outside beside (string-append runs "/link.jsonl") (string-append runs "/way/private.jsonl") (string-append runs "/../../private.jsonl")))))

(test "a session whose entries go round in a ring is read once"
  (let ([file (string-append runs "/ring.jsonl")])
    (write-session! file (user "a" "b" "first") (user "b" "a" "second"))
    (let ([watched (pi/client:run-chat chat file)])
      (test-runner:wait-until (lambda () (pair? (said watched))))
      (check-equal? '("first" "second") (said watched)))))

(test "a session over 8 MB is not read, and its row shows what is known of the run"
  (let ([file (string-append runs "/big.jsonl")])
    (write-session! file (user "a" #f (make-string (* 8 1024 1024) #\x)))
    (check-equal? #f (pi/client:run-chat chat file))
    (run-with! "r6" "heavy" file)
    (check-equal? #f (opens-alone? "heavy"))))

(test "what a run wrote while its session was being read is read after"
  (let ([file (string-append runs "/late.jsonl")])
    (write-session! file (user "a" #f "first"))
    (let ([watched (pi/client:run-chat chat file)])
      ;; The reader ends, but its end is taken in only once this test waits,
      ;; and the main thread may not sleep.
      (let ([until (add-duration (current-time) (make-time 'time-duration 500000000 0))])
        (let spin () (when (time<? (current-time) until) (spin))))
      (call-with-port (open-file-output-port file (file-options no-fail no-truncate append) (buffer-mode block) (native-transcoder))
        (lambda (p) (put-string p (user "b" "a" "second"))))
      (check (eq? watched (pi/client:run-chat chat file)))
      (test-runner:wait-until (lambda () (equal? '("first" "second") (said watched)))))))

(test "a run's session is let go with the chat that showed it"
  (let ([file (string-append runs "/kept.jsonl")])
    (write-session! file (user "a" #f "first"))
    (run-with! "r7" "keeper" file)
    (agents:open (child "keeper"))
    (settle!)
    (let ([view (views:buffer (pi-test/chat:view))] [watched (pi/client:run-chat chat file)])
      (check (eq? watched (chat/conversation:shown-in view)))
      (test-user:press! "q")
      (buffers:kill! view)
      (settle!)
      (check (not (eq? watched (pi/client:run-chat chat file)))))))

(test "two calls that tell of one run keep the newer, and the chat goes on telling of its subagents"
  (let ([reports (pi-test/chat:reports-during
                   (lambda ()
                     (for-each (lambda (id agent)
                                 (call! id)
                                 (update! id (details "twice" (cons "progress" (vector (progress 0 agent "running"))))))
                       '("r8" "r9") '("older" "newer"))
                     (test-runner:wait-until (lambda () (child "newer")))
                     (settle!)))])
    (check-equal? '() reports)
    (check-equal? #f (child "older"))))

(define (start-background! id run task)
  (let ([arguments `(("agent" . "delegate") ("task" . ,task) ("async" . #t))])
    (test-pi:say! f (test-pi:event "agent_start")
                  (test-pi:event "tool_execution_start" (cons "toolCallId" id) '("toolName" . "subagent") (cons "args" arguments))
                  (test-pi:event "tool_execution_end" (cons "toolCallId" id) '("toolName" . "subagent") '("isError" . #f)
                    (cons "result" (list '("content" . #()) (cons "details" (details run (cons "asyncId" run) '("results" . #())))))))))

(define (snapshot-run id)
  (list (cons "id" id) '("label" . "delegate") '("state" . "running")
        (cons "children" (vector '(("id" . "step:0") ("label" . "delegate") ("state" . "running") ("activity" . (("currentTool" . "bash"))))))))

(test "each background run is told with what it was asked, and one whose only step is itself has no subagent"
  (start-background! "b1" "back-1" "Count the files here\nthen report")
  (start-background! "b2" "back-2" "Run the tests")
  (test-pi:say! f (test-pi:ui-request "w" "setWidget" '("widgetKey" . "subagent-async")
                    (cons "widgetLines" (vector (string-append "PI_SUBAGENT_ASYNC_JSON:"
                      (json->string (list '("kind" . "pi-subagents.async-status-snapshot") '("version" . 1)
                                          (cons "runs" (vector (snapshot-run "back-1") (snapshot-run "back-2"))))))))))
  (test-runner:wait-until (lambda () (child "Run the tests")) (lambda () (below)))
  (let ([told (map child '("Count the files here" "Run the tests"))])
    (check-equal? '("Working" "Working") (map agents:status-text told))
    (check-equal? '("bash" "bash") (map agents:detail told))
    (check-equal? '(() ()) (map agents:children told))))

(define (snapshot! . runs)
  (test-pi:say! f (test-pi:ui-request "w" "setWidget" '("widgetKey" . "subagent-async")
                    (cons "widgetLines" (vector (string-append "PI_SUBAGENT_ASYNC_JSON:"
                      (json->string (list '("kind" . "pi-subagents.async-status-snapshot") '("version" . 1) (cons "runs" (list->vector runs))))))))))

(define (start-workflow! id run args)
  (test-pi:say! f (test-pi:event "agent_start")
                (test-pi:event "tool_execution_start" (cons "toolCallId" id) '("toolName" . "subagent") (cons "args" (list '("workflow" . "parallel") (cons "args" args))))
                (test-pi:event "tool_execution_end" (cons "toolCallId" id) '("toolName" . "subagent") '("isError" . #f)
                  (cons "result" (list '("content" . #()) (cons "details" (list '("mode" . "workflow") (cons "runId" run) (cons "asyncId" run) '("results" . #()))))))))

(define (step name) (list (cons "id" name) '("kind" . "step") (cons "label" name) '("state" . "running") '("agent" . "delegate")))

(define (workflow-run id label . steps)
  (list (cons "id" id) '("kind" . "workflow") (cons "label" label) '("state" . "running") (cons "children" (list->vector steps))))

(define (tasks . texts) (list->vector (map (lambda (text) (list '("agent" . "delegate") (cons "task" text))) texts)))

(test "the subagents of a run given several tasks are each told by their own, whatever order they start in"
  (start-workflow! "w1" "flow-1" (list (cons "tasks" (tasks "Count the **files**" "Run the tests"))))
  (start-workflow! "w2" "flow-2" (list (cons "chain" (vector '(("agent" . "scout") ("task" . "Look around")) (list (cons "parallel" (tasks "Fix it" "Test it")))))))
  (start-workflow! "w3" "flow-3" (list (cons "tasks" (tasks "Only this"))))
  (snapshot! (workflow-run "flow-1" "delegate, delegate" (step "task-2") (step "task-1"))
             (workflow-run "flow-2" "scout, delegate, delegate" (step "step-1") (step "step-2-2") (step "step-2-1"))
             (workflow-run "flow-3" "delegate" (step "task-1"))
             (workflow-run "flow-4" "a script" (step "sweep")))
  (test-runner:wait-until (lambda () (child "a script")) (lambda () (below)))
  (check-equal? '(("2 tasks" "Run the tests" "Count the files") ("3 tasks" "Look around" "Test it" "Fix it") ("Only this") ("a script" "sweep"))
    (map (lambda (a) (cons (agents:title a) (map agents:title (agents:children a))))
         (filter (lambda (a) (member (agents:title a) '("2 tasks" "3 tasks" "Only this" "a script"))) (agents:children (agent))))))
