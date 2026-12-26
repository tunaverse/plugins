#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (tables) (ask) (agents) (buffers) (files) (layout) (views) (jsonrpc) (chat) (chat conversation) (acp client)
        (acp) (acp-test) (acp-test fake) (chat-test) (acp-test chat))

(define home (getenv "HOME"))

(define s (acp-test/chat:shown home))

(define (agent-of s) (car (agents:in-buffer (chat/conversation:buffer s))))

(define (state a) (list (agents:status a) (agents:description a)))

(define (below a) (map (lambda (c) (cons (agents:title c) (state c))) (agents:children a)))

(define (state-is! expected)
  (test-runner:wait-for-value expected (lambda () (cons (state (agent-of s)) (below (agent-of s)))))
  (test-user:settle))

(define (elsewhere!) (layout:switch-to-buffer (or (buffers:find "elsewhere") (buffers:make "elsewhere" ""))))

(define (announced id . fields) (list 'tell #f (cons* '("sessionUpdate" . "subagent_update") (cons "sessionId" id) fields)))

(define (below-of parent id . fields) (cons* 'tell parent (cddr (apply announced id fields))))

(define (state-of name . fields) (cons "state" (cons (cons "state" name) fields)))

(define running (state-of "running"))

(define done (state-of "idle" '("stopReason" . "end_turn")))

(define (says id text)
  (list 'tell id (list '("sessionUpdate" . "agent_message_chunk") '("messageId" . "m") (cons "content" (list '("type" . "text") (cons "text" text))))))

(define (sends! . steps) (acp/client:send! s (format "~{~s~^ ~}" steps)))

(define (answers) (acp-test/fake:answers (acp-test:agent-pid s)))

(define (last-answer) (let ([all (answers)]) (and (pair? all) (car (reverse all)))))

(define (question-count-is! n)
  (test-runner:wait-until (lambda () (= n (length (acp/client:waiting-questions s)))))
  (test-user:settle))

(define (answer-count-is! n) (test-runner:wait-until (lambda () (= n (length (answers))))))

(define (askers) (acp-test/chat:texts "chat-asker"))

;; What agents:answer asks for an agent when the first answer is chosen, or
;; #f when it shows the chat instead.
(define (answered! a)
  (let ([asked #f])
    (options:with ([ask:multiple-choice-reader (lambda (question options) (set! asked question) (ask:option-value (car options)))])
      (agents:answer a))
    (test-user:settle)
    asked))

(elsewhere!)

(test "a chat's subagents stand under it, at any depth, with what each does; it works while they do"
  (sends! '(title "Parser") (announced "a" '("title" . "Review\nrm -rf /") running) (below-of "a" "b" '("cwd" . "/work/tree") running)
    '(tell "b" (("sessionUpdate" . "tool_call") ("toolCallId" . "t") ("title" . "make test") ("kind" . "execute") ("status" . "in_progress")))
    '(say "m1" "Started it"))
  (acp-test:idle s)
  (state-is! '((working "1 subagent working") ("Review" working "Working, with 1 subagent")))
  (let ([b (car (agents:children (car (agents:children (agent-of s)))))])
    (check-equal? '("Subagent" "/work/tree/" (working "Working: make test")) (list (agents:title b) (agents:folder b) (state b)))))

(test "one that works on after the chat's turn ends it: finished with its last reply, or failed with why, and the chat says which failed"
  (sends! (announced "a" '("title" . "Review") running) (says "a" "## No `fault` found\n\nin the parser") (says "b" "All pass")
    (announced "c" '("title" . "Tests") running)
    (list 'later "over" (below-of "a" "b" done) (announced "a" done)
          (announced "c" (state-of "idle" '("stopReason" . "error") '("error" . (("code" . -32000) ("message" . "Out of tokens"))))))
    '(say "m2" "Over"))
  (acp-test:idle s)
  (state-is! '((working "2 subagents working") ("Review" working "Working, with 1 subagent") ("Tests" working "Working")))
  (acp-test/fake:open-gate! "over")
  (state-is! '((finished "Finished, 1 subagent failed: Over") ("Review" finished "Finished: No fault found") ("Tests" failed "Failed: Out of tokens")))
  (agents:mark-seen! (agent-of s))
  (sends! '(say "m3" "Next"))
  (state-is! '((finished "Finished, 1 subagent failed: Next") ("Tests" failed "Failed: Out of tokens")))
  ;; Its failure stays news until it is opened itself.
  (agents:mark-seen! (car (agents:children (agent-of s))))
  (state-is! '((idle "Idle: Next"))))

(test "a subagent's question is drawn in the chat with its name, told as its own, and its keys answer the subagent"
  (sends! (announced "a" '("title" . "Review\nrm -rf /") running) '(subagent-asks "a" "p1" "Drop the table" () ()))
  (question-count-is! 1)
  (state-is! '((waiting "Review asks: Drop the table") ("Review" waiting "Asks: Drop the table")))
  (check-equal? 1 (length (agents:that-need-you)))
  (check-equal? "p1 allow-once" (begin (test-user:press! "C-x a TAB y") (test-runner:wait-until last-answer) (last-answer)))
  (check (eq? (chat/conversation:buffer s) (views:buffer (chat-test:view))))
  (question-count-is! 0)
  (check-equal? '() (askers))
  (elsewhere!)
  (state-is! '((working "1 subagent working") ("Review" working "Working"))))

(test "the chat and two subagents ask at once: each question is its own, the chat draws all three, and an answer from anywhere reaches the one that asked"
  (sends! (announced "a" '("title" . "Review") running) (announced "c" '("title" . "Tests") '("cwd" . "/work/tree") running)
    '(subagent-asks "a" "call" "rm -r build" () ()) '(pause 0.05) '(subagent-asks "c" "call" "rm -r build" () ()) '(pause 0.05)
    '(tool "own" "Edit notes.txt" "edit") '(ask "own"))
  (question-count-is! 3)
  (state-is! '((waiting "Review asks (1 of 3): rm -r build") ("Review" waiting "Asks: rm -r build") ("Tests" waiting "Asks: rm -r build folder: /work/tree")))
  (chat/conversation:show! s)
  (test-user:settle)
  (check-equal? '("Review asks" "Tests asks") (askers))
  (check-equal? 3 (length (acp-test/chat:elements "chat-question")))
  (elsewhere!)
  (check-equal? "Tests asks: rm -r build folder: /work/tree " (answered! (cadr (agents:children (agent-of s)))))
  (question-count-is! 2)
  (answer-count-is! 2)
  (check-equal? '("a") (map (lambda (p) (acp/client:session-id (acp/client:question-session p)))
                            (filter (lambda (p) (acp/client:session-parent (acp/client:question-session p))) (acp/client:waiting-questions s))))
  (check-equal? "Review asks: rm -r build " (answered! (agent-of s)))
  (question-count-is! 1)
  (answer-count-is! 3)
  (check-equal? '(waiting "Asks: Edit notes.txt path: /tmp/notes.txt") (state (agent-of s)))
  (chat/conversation:answer-question! s (acp/client:question-id (car (acp/client:waiting-questions s))) 2)
  (acp-test:idle s)
  (check-equal? '("call allow-once" "call allow-once" "own reject") (list-tail (answers) 1)))

(test "a subagent's permission that holds what Tuna does not show is answered only in the chat, which names a session by its title"
  (elsewhere!)
  (sends! (announced "a" '("title" . "Review") running) (announced "c" '("title" . "Tests") running)
    '(subagent-asks "a" "p3" "Plan" ((("type" . "session") ("sessionId" . "c")) (("type" . "content") ("content" . (("type" . "image"))))) ()))
  (question-count-is! 1)
  (check-equal? '(waiting "Review asks: Plan") (state (agent-of s)))
  (check-equal? '() (agents:question-answers (car (agents:questions (agent-of s)))))
  (check-equal? #f (answered! (agent-of s)))
  (check-equal? '("Plan" "Not shown here: a session, Tests" "Not shown here: an image") (acp-test/chat:question-lines))
  (check-equal? '("TAB goes to the answers") (chat-test:press! "y"))
  (test-user:press! "TAB n")
  (test-runner:wait-until (lambda () (equal? "p3 reject" (last-answer))))
  (elsewhere!))

(test "one the agent loses sight of tells no state, and the chat neither works for it nor is finished by it"
  (sends! (announced "a" running) (announced "c" done) '(say "m4" "Done"))
  (state-is! '((working "1 subagent working") ("Review" working "Working") ("Tests" finished "Finished")))
  (agents:mark-seen! (agent-of s))
  (sends! (announced "a" (state-of "unknown")) '(stop "cancelled"))
  (state-is! '((idle "Idle") ("Review" unknown "Tells no state")))
  (sends! (announced "a" running) (announced "a" done))
  (state-is! '((finished "Finished: Done") ("Review" finished "Finished: No fault found"))))

(test "a subagent opens as a chat of its own conversation, which takes nothing, follows it and goes back to its agent's"
  (sends! (announced "a" running)
    '(tell "a" (("sessionUpdate" . "session_message") ("messageId" . "c") ("recipientSessionId" . "a") ("content" . #((("type" . "text") ("text" . "Read the lexer"))))))
    (says "a" "Looking at the lexer") '(say "m5" "Asked"))
  (acp-test:idle s)
  (chat/conversation:show! s)
  (test-user:settle)
  (let ([b (chat/conversation:buffer s)])
    (agents:open (find (lambda (c) (string=? (agents:title c) "Review")) (agents:children (agent-of s))))
    (test-user:settle)
    (let ([view (views:buffer (chat-test:view))])
      (check-equal? "*fake subagent: Review*" (buffers:name view))
      (check-equal? '("Read the lexer") (acp-test/chat:texts "chat-user-message"))
      (check-equal? '("in the parser" "Read the lexer" "Looking at the lexer") (acp-test/chat:texts "rich-text-paragraph"))
      (check-equal? (list (string-append "Subagent of " (buffers:name b) " · Working Back")) (acp-test/chat:texts "chat-parent-line"))
      (check-equal? '() (acp-test/chat:elements "chat-prompt"))
      (check-equal? (list s) (chat/conversation:chats-for #f))
      (sends! (says "a" " and the parser") (announced "a" done))
      (acp-test:idle s)
      (test-runner:wait-until
        (lambda () (equal? (list (string-append "Subagent of " (buffers:name b) " · Finished Back")) (acp-test/chat:texts "chat-parent-line"))))
      (check-equal? '("in the parser" "Read the lexer" "Looking at the lexer and the parser") (acp-test/chat:texts "rich-text-paragraph"))
      (test-user:press! "q")
      (test-user:settle)
      (check (eq? b (views:buffer (chat-test:view))))
      (buffers:kill! view)))
  (elsewhere!))

(define (audit-header)
  (find (lambda (text) (and (>= (string-length text) 11) (string=? "agent Audit" (substring text 0 11)))) (acp-test/chat:texts "chat-header")))

(test "a subagent has a row where it was started, which says how it stands and opens it, after it has left the block too"
  (sends! (announced "z" '("title" . "Audit the parser") running) (says "z" "Nothing wrong") '(say "m6" "Asked it"))
  (acp-test:idle s)
  (chat/conversation:show! s)
  (test-user:settle)
  (check-equal? "agent Audit the parser · running" (audit-header))
  (sends! (announced "z" (state-of "idle" '("stopReason" . "error"))))
  (acp-test:idle s)
  (test-user:settle)
  (check-equal? "agent Audit the parser · failed" (audit-header))
  (sends! (announced "z" done))
  (acp-test:idle s)
  (acp/client:send! s "(say \"m7\" \"Next\")")
  (acp-test:idle s)
  (chat/conversation:leave-ended! s)
  (test-user:settle)
  (check-equal? "agent Audit the parser" (audit-header))
  (check-equal? #f (member "Audit the parser" (acp-test/chat:texts "chat-subagent-title")))
  (let ([b (chat/conversation:buffer s)])
    (chat-test:at! b "agent Audit")
    (test-user:press! "RET")
    (test-user:settle)
    (let ([view (views:buffer (chat-test:view))])
      (check-equal? "*fake subagent: Audit the parser*" (buffers:name view))
      (check (member "Nothing wrong" (acp-test/chat:texts "rich-text-paragraph")))
      (buffers:kill! view)))
  (elsewhere!))

(test "messages between sessions stay out of the chat and can be read in the events log"
  (sends! '(tell #f (("sessionUpdate" . "session_message") ("messageId" . "x") ("recipientSessionId" . "a") ("content" . #((("type" . "text") ("text" . "Look in the lexer")))))))
  (acp-test:idle s)
  (test-user:settle)
  (chat/conversation:show! s)
  (test-user:settle)
  (check-equal? #f (exists (lambda (class) (member "Look in the lexer" (acp-test/chat:texts class))) '("chat-reply" "chat-notice" "chat-tool-call")))
  (chat-test:run! acp:show-events)
  (let ([text (chat-test:text (jsonrpc:events-buffer (acp/client:session-connection s)))] [sent "\"text\":\"Look in the lexer\"}]"])
    (check (let find ([i (- (string-length text) (string-length sent))])
             (and (>= i 0) (or (string=? sent (substring text i (+ i (string-length sent)))) (find (- i 1)))))))
  (layout:reset-layout)
  (elsewhere!))

(test "a file a subagent edited is read again in the buffer that visits it"
  (let ([path (string-append home "/notes.txt")])
    (call-with-output-file path (lambda (p) (put-string p "apple\n")) 'replace)
    (let ([b (files:visit path)])
      (sends! (announced "a" running) (list 'write path "pear\n")
        (list 'tell "a" (list '("sessionUpdate" . "tool_call") '("toolCallId" . "e") '("title" . "Edit") '("kind" . "edit") '("status" . "in_progress")
                              (cons "content" (vector (list '("type" . "diff") (cons "path" path) '("oldText" . "apple") '("newText" . "pear"))))))
        '(tell "a" (("sessionUpdate" . "tool_call_update") ("toolCallId" . "e") ("status" . "completed"))))
      (test-runner:wait-for-value "pear\n" (lambda () (chat-test:text b))))))

(test "ending the chat asks while only a subagent works, and answers what it asked as cancelled"
  (sends! (announced "a" running) '(subagent-asks "a" "p4" "More" () ()))
  (question-count-is! 1)
  (acp-test:idle s)
  (chat/conversation:show! s)
  (let ([asked '()])
    (options:with ([ask:y-or-n-reader (lambda (question) (set! asked (cons question asked)) #f)])
      (chat-test:run! chat:stop))
    (check-equal? '("Fake is working; stop it and end the chat? ") asked)
    (check (memq s (acp/client:sessions)))))

(test "when the agent ends, its subagents have stopped and ask nothing"
  (acp-test/fake:kill! (acp-test:agent-pid s))
  (test-runner:wait-until (acp-test:activity-is? s 'exited))
  (test-user:settle)
  (check-equal? '((stopped "Stopped") ("Review" stopped "Stopped")) (cons (state (agent-of s)) (below (agent-of s))))
  (check-equal? '() (acp-test/chat:elements "chat-question"))
  (test-user:press! "C-c C-x")
  (acp-test:idle s)
  (test-user:settle)
  (check-equal? '() (below (agent-of s))))

(test "a chat with an agent that tells of no subagents has none, and asks as before"
  (acp-test/chat:define-agent! 'plain "Plain" '("ACP_FAKE_NO_SUBAGENTS" . "1"))
  (let ([p (acp/client:start 'plain home)])
    (acp-test:idle p)
    (acp/client:send! p (format "~s (ask-to-run \"q\" \"echo ok\" () ())" (announced "a" running)))
    (acp-test:permission p "q")
    (test-user:settle)
    (check-equal? '((waiting "Asks: echo ok")) (cons (state (agent-of p)) (below (agent-of p))))
    (acp/client:close! p)))
