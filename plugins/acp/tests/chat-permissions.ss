#!tuna
(import (tuna) (test) (test-user) (test-runner) (hooks) (agents) (buffers) (views) (layout) (chat) (chat conversation) (acp client) (acp) (acp-test)
        (acp-test fake) (chat-test fake-talks) (chat-test fake-agents) (chat-test) (acp-test chat))

(define home (getenv "HOME"))

(define s (acp-test/chat:shown home))

(define (answers) (acp-test/fake:answers (acp-test:agent-pid s)))

(define (in-prompt?) (= (views:point (chat-test:view)) (chat/conversation:prompt-end s)))

(define (asked! session id)
  (acp/client:send! session (format "(tool ~s \"Edit notes.txt\" \"edit\") (ask ~s) (say ~s \"Went on\")" id id (string-append "after-" id)))
  (acp-test:permission session id)
  (test-user:settle))

(define (elsewhere!) (layout:switch-to-buffer (buffers:make "other" "")))

(test "a permission the agent asks for is a question: the tool call's title, its diff and its options keyed y, ! and n; point stays in the prompt, the agent needs you, and the session waits"
  (test-user:type! "draft")
  (asked! s "t1")
  (let ([question (car (acp-test/chat:elements "chat-question"))])
    (check-equal? '("Edit notes.txt") (map test-user:element-text (test-user:elements question "chat-header")))
    (check-equal? '("apple") (map test-user:element-text (test-user:elements question "chat-removed")))
    (check-equal? '("pear") (map test-user:element-text (test-user:elements question "chat-added")))
    (check-equal? '("Yes (y)" "Always (!)" "No (n)")
      (map test-user:element-text (test-user:elements (car (test-user:elements question "chat-answers")) "ui-label"))))
  (check (in-prompt?))
  (test-user:type! "!")
  (check-equal? "draft!" (chat-test:prompt-text s))
  (check-equal? 1 (length (agents:that-need-you)))
  (check-equal? 'waiting (acp/client:session-activity s)))

(test "C-x a shows the chat of a question you have not looked at first, then the one you left; TAB goes to its first answer, and RET answers with the answer at point and the question leaves"
  (let ([e (chat-test/fake-talks:start 'echo home)])
    (chat-test/fake-talks:ask! e "d1" "Echo?" '(((label . "Sure") (key . #f) (value . sure))))
    (test-user:settle)
    (check-equal? 2 (length (agents:that-need-you)))
    (elsewhere!)
    (test-user:press! "C-x a TAB")
    (check (eq? (chat/conversation:buffer e) (views:buffer (chat-test:view))))
    (test-user:press! "RET")
    (check-equal? '(("d1" . sure)) (chat-test/fake-talks:talk-answered e))
    (check-equal? 1 (length (agents:that-need-you)))
    (test-user:press! "C-x a TAB")
    (check (eq? (chat/conversation:buffer s) (views:buffer (chat-test:view))))
    (test-user:press! "RET")
    (acp-test:idle s)
    (test-user:settle)
    (check-equal? '("t1 allow-once") (answers))
    (check-equal? '(tool "t1" done) (assoc 'tool (acp-test:transcript s)))
    (check-equal? '() (agents:that-need-you))
    (chat-test/fake-talks:end! e)
    (chat/conversation:show! s)))

(test "in a question, ! allows always and n rejects once; the call fails and the agent goes on; a key no answer has is refused"
  (asked! s "t2")
  (chat-test:press! "C-x a TAB")
  (check-equal? '("no answer on a") (chat-test:press! "a"))
  (test-user:press! "!")
  (test-runner:wait-until (lambda () (= 2 (length (answers)))))
  (asked! s "t3")
  (chat-test:press! "C-x a TAB")
  (test-user:press! "n")
  (acp-test:idle s)
  (check-equal? '("t1 allow-once" "t2 allow-always" "t3 reject") (answers))
  (check-equal? 'failed (acp/client:tool-call-status (find (lambda (i) (and (acp/client:tool-call? i) (equal? "t3" (acp/client:tool-call-id i)))) (acp/client:session-transcript s))))
  (check-equal? '(reply "Went on") (car (reverse (acp-test:transcript s)))))

(test "C-c C-k in a question answers it cancelled"
  (asked! s "t4")
  (chat-test:press! "C-x a TAB")
  (test-user:press! "C-c C-k")
  (acp-test:idle s)
  (test-user:settle)
  (check-equal? "t4 cancelled" (car (reverse (answers))))
  (check-equal? '() (acp-test/chat:elements "chat-question")))

(test "a permission an entry of acp/client:permission-responders answers is never a question: the session stays working and nothing says the agent asks"
  (let ([allow (lambda (session p) (acp-test:option-of p (acp/client:permission-kind allow-once)))]
        [activities '()])
    (hooks:add! acp/client:permission-responders allow)
    (hooks:add! acp/client:activity-changed (lambda (session old new) (set! activities (cons new activities))))
    (acp/client:send! s "(tool \"t5\" \"Edit notes.txt\" \"edit\") (ask \"t5\") (gate \"answered\")")
    (test-runner:wait-until (lambda () (member "t5 allow-once" (answers))))
    (test-user:settle)
    (check-equal? '() (acp-test/chat:elements "chat-question"))
    (check-equal? '() (agents:that-need-you))
    (acp-test/fake:open-gate! "answered")
    (acp-test:idle s)
    (check-equal? '(working idle) (reverse activities))
    (hooks:remove! acp/client:permission-responders allow)))

(test "a plan to approve is drawn as Markdown, without the plan's text and file that Claude gives the tool"
  (let ([plan "## Todo\n\n- [ ] Write the **file**"])
    (acp/client:send! s (format "(tool \"p1\" \"Approve Plan\" \"switch_mode\") (ask-to-run \"p1\" \"Ready to code?\" (~s) ((\"plan\" . ~s) (\"planFilePath\" . \"/tmp/plans/a.md\")))"
                         plan plan))
    (acp-test:permission s "p1")
    (chat/conversation:show! s)
    (test-user:settle)
    (let ([question (car (acp-test/chat:elements "chat-question"))])
      (check-equal? '("Todo") (map test-user:element-text (test-user:elements question "rich-text-heading")))
      (check-equal? '("file") (map test-user:element-text (test-user:elements question "rich-text-strong")))
      (check-equal? '() (test-user:elements question "chat-message")))
    (chat-test:press! "C-x a TAB")
    (test-user:press! "n")
    (acp-test:idle s)))

(test "a call you declined says so, and one that failed by itself says that"
  (define (fails! id answer)
    (acp/client:send! s
      (format "(tool ~s \"Run ~a\" \"execute\") (ask ~s) (tell #f ((\"sessionUpdate\" . \"tool_call_update\") (\"toolCallId\" . ~s) (\"status\" . \"failed\")))" id id id id))
    (let ([p (acp-test:permission s id)])
      (acp/client:answer-permission! s p (find (lambda (o) (eq? answer (acp/client:permission-option-kind o))) (acp/client:permission-options p))))
    (acp-test:idle s)
    (test-user:settle)
    (car (reverse (acp-test/chat:texts "chat-tool-call"))))
  (check-equal? '("Run d1 · declined" "Run d2 · failed") (list (fails! "d1" 'reject-once) (fails! "d2" 'allow-once))))
