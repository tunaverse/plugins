(import (tuna) (test) (test-user) (test-runner) (options) (tables) (ask) (agents) (buffers) (layout) (chat) (acp) (acp-chat) (acp-test) (acp-test fake)
        (chat-test) (acp-chat-test))

(define s (acp-chat-test:shown (getenv "HOME")))

(define (agent-of s) (car (agents:in-buffer (chat:buffer s))))

(define (state s) (let ([a (agent-of s)]) (list (agents:status a) (agents:description a))))

(define (state-is expected)
  (test-runner:wait-for-value expected (lambda () (state s)))
  (test-user:settle))

(layout:switch-to-buffer (buffers:make "elsewhere" ""))

(test "an ACP chat is an agent with the session's title, what its unfinished tool does, and its last reply's first line"
  (acp:send! s "(title \"Parser\") (tool \"t1\" \"make test\" \"execute\") (gate \"tool\") (done \"t1\") (say \"m1\" \"Passes\\nAll of it\")")
  (state-is '(working "Working: make test"))
  (check-equal? '("Parser" "Fake") (list (agents:title (agent-of s)) (agents:program (agent-of s))))
  (acp-test/fake:open-gate! "tool")
  (state-is '(finished "Finished: Passes")))

(test "a permission makes it wait; once it is answered the turn goes on"
  (acp:send! s "(tool \"t2\" \"Edit notes.txt\" \"edit\") (ask \"t2\") (say \"m2\" \"Went on\")")
  (state-is '(waiting "Asks: Edit notes.txt"))
  (let ([p (acp-test:permission s "t2")])
    (chat:answer-question! s (acp:permission-id p) 0))
  (state-is '(finished "Finished: Went on"))
  (check-equal? '("t2 allow-once") (acp-test/fake:answers (acp-test:agent-pid s))))

;; What agents:answer asks for a permission to run, or #f when it opens the
;; chat, with what the question there shows.
(define (answered! id title texts input)
  (acp:send! s (format "(tool ~s \"x\" \"execute\") (ask-to-run ~s ~s ~s ~s)" id id title texts input))
  (acp-test:permission s id)
  (test-user:settle)
  (let ([asked #f])
    (options:with ([ask:multiple-choice-reader (lambda (question options) (set! asked question) (ask:option-value (car options)))])
      (agents:answer (agent-of s)))
    (test-user:settle)
    (let ([shown (acp-chat-test:question-lines)])
      (unless asked
        (chat:answer-question! s (acp:permission-id (acp-test:permission s id)) 2))
      (acp-test:idle s)
      (test-user:settle)
      (layout:switch-to-buffer (buffers:find "elsewhere"))
      (list asked shown))))

(define (last-answer) (car (reverse (acp-test/fake:answers (acp-test:agent-pid s)))))

(test "a command of one line is answered from anywhere, with the whole of it asked, and what its tool is given"
  (check-equal? '("Parser asks: rm -r build Clean the build " ())
    (answered! "r1" "rm -r build" '("Clean the build") '(("command" . "rm -r build") ("description" . "Clean the build"))))
  (check-equal? "r1 allow-once" (last-answer))
  (check-equal? '("Parser asks: mcp__db__query sql: drop table orders " ())
    (answered! "r2" "mcp__db__query" '() '(("sql" . "drop table orders")))))

(test "a permission with more than a line to say is never answered unseen: the chat opens and shows it whole"
  (check-equal? '(#f ("echo ok" "rm -rf /important"))
    (answered! "w1" "echo ok\nrm -rf /important" '() '(("command" . "echo ok\nrm -rf /important"))))
  (check-equal? "w1 reject" (last-answer))
  (check-equal? '(#f ("Ready to code?" "Plan:" "drop the production table"))
    (answered! "w2" "Ready to code?" '("Plan:\ndrop the production table") '()))
  (check-equal? '(#f ("mcp__db__query" "sql: drop table orders" "times: 3"))
    (answered! "w3" "mcp__db__query" '() '(("sql" . "drop table orders") ("times" . 3)))))

(test "a permission to edit shows its diff in the chat, and is not answered from elsewhere"
  (acp:send! s "(tool \"e1\" \"Edit notes.txt\" \"edit\") (ask \"e1\")")
  (acp-test:permission s "e1")
  (test-user:settle)
  (options:with ([ask:multiple-choice-reader (lambda (question options) (error 'agents-test "asked" question))])
    (agents:answer (agent-of s)))
  (test-user:settle)
  (check-equal? '("Edit notes.txt" "apple" "pear") (acp-chat-test:question-lines))
  (chat:answer-question! s (acp:permission-id (acp-test:permission s "e1")) 2)
  (acp-test:idle s)
  (test-user:settle)
  (layout:switch-to-buffer (buffers:find "elsewhere")))

(test "a turn that fails says why; one you stopped is no news"
  (for-each
    (lambda (script description)
      (acp:send! s script)
      (state-is (list 'failed description)))
    '("(fail -32603 \"Internal error: overloaded\")" "(stop \"refusal\")" "(stop \"max_tokens\")")
    '("Failed: Internal error: overloaded" "Failed: The model refused" "Failed: The turn was cut short"))
  (agents:mark-seen! (agent-of s))
  (acp:send! s "(gate \"never\")")
  (state-is '(working "Working"))
  (agents:stop (agent-of s))
  (state-is '(idle "Idle")))

(test "an agent that exits in the middle of a turn has failed, with what the chat says; one that cannot start too"
  (acp:send! s "(exit 1 \"no memory\\n\")")
  (state-is '(failed "Failed: Fake exited with status 1."))
  (tables:set! acp:agents 'missing (acp:agent "Missing" '("/no/such/program")))
  (let ([m #f])
    (test-runner:reports-during
      (lambda ()
        (set! m (acp:start 'missing (getenv "HOME")))
        (test-runner:wait-until (lambda () (eq? 'exited (acp:session-activity m))))
        (test-user:settle)))
    (check-equal? 'failed (agents:status (agent-of m)))
    (let ([said (agents:description (agent-of m))])
      (check-equal? "Failed: Missing could not start" (substring said 0 (string-length "Failed: Missing could not start"))))))

(test "agents:start offers a chat with acp-chat:agent"
  (check-equal? '("Fake chat") (map car (agents:start-choices "/src/")))
  (options:with ([acp-chat:agent 'missing])
    (check-equal? '("Missing chat") (map car (agents:start-choices "/src/")))))
