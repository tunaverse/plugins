#!tuna
(import (tuna) (test) (test-user) (test-runner) (chai-test) (chai client) (chai records) (chai) (chat) (chat conversation) (chat-test)
        (agents) (buffers) (views) (layout))

(define (home . names) (apply string-append (getenv "HOME") (map (lambda (n) (string-append "/" n)) names)))

(chai-test:write-file! (home ".config/chai/lib/careful.sls")
  "#!chai
(plugin careful)
(import (chai) (tools))

(define (%ask-to-force next call)
  (let ([command (tools:argument call \"command\" \"\")])
    (if (string=? command \"echo force\")
        (let ([answer (tools:ask! call \"May the agent force it? yes, or why not\")])
          (if (string=? answer \"yes\") (next call) (tools:refused (string-append \"The user did not allow it: \" answer))))
        (next call))))

(advice-add! tools:run %ask-to-force)
")

(chai-test:serve! "(import (careful))")

(define s (chai-test:started))

(define (questions) (chai-test:texts "chat-question"))

(define (asked)
  (chai-test:waiting-for (lambda () (and (pair? (questions)) (agent) (eq? (agents:status (agent)) (agents:status-name waiting))))))

(define (agent) (chat/conversation:agent-of s))

(test "a question of ask stands in the chat and in the agents list, and its answer reaches the model"
  (chai-test:say! (chai-test:script "thanks" (list (chai-test:tool "ask" "question" "Which way?"))))
  (asked)
  (check (chai-test:contains? (car (questions)) "Which way?"))
  (check (memq (agent) (agents:that-need-you)))
  (agents:open (agent))
  (test-user:settle)
  (check-equal? s (chat-test:current))
  (test-user:press! "TAB")
  (test-user:type! "left")
  (test-user:press! "RET")
  (chai-test:done s)
  (chai-test:waiting-for (lambda () (null? (questions))))
  (chat-test:at! (chat/conversation:buffer s) "ask Which way?")
  (test-user:press! "TAB")
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "left"))))

(test "a guard's question is answered the same, and Cancel stops its call"
  (chat/conversation:show! s)
  (chai-test:say! (chai-test:script "after" (list (chai-test:tool "bash" "command" "echo force"))))
  (asked)
  (check (chai-test:contains? (car (questions)) "May the agent force it?"))
  (agents:open (agent))
  (test-user:press! "TAB")
  (test-user:type! "yes")
  (test-user:press! "RET")
  (chai-test:done s)
  (check (chai-test:contains? (chai-test:shown s) "echo force"))
  (chat/conversation:show! s)
  (chai-test:say! (chai-test:script "cancelled then" (list (chai-test:tool "bash" "command" "echo force"))))
  (asked)
  (agents:open (agent))
  (test-user:press! "C-c C-k")
  (chai-test:done s)
  (chai-test:waiting-for (lambda () (null? (questions))))
  (check (chai-test:contains? (chai-test:shown s) "stopped")))
