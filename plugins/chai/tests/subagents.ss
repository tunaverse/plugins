#!tuna
(import (tuna) (test) (test-user) (test-runner) (chai-test) (chai client) (chai records) (chai) (chat) (chat conversation) (chat-test)
        (agents) (buffers) (views) (layout))

(chai-test:serve!)

(define s (chai-test:started))

(define (questions) (chai-test:texts "chat-question"))

(define (agent) (chat/conversation:agent-of s))

(define (child) (car (chai/client:session-children s)))

(define child-task
  (chai-test:script "child done" (list (chai-test:tool "ask" "question" "Which way?"))))

(test "a subagent's question stands in its agent's chat, and the agents list holds it below its agent"
  (chai-test:say! (chai-test:script "waiting" (list (chai-test:tool "subagent" "task" child-task "title" "Scout"))))
  (chai-test:waiting-for (lambda () (pair? (questions))))
  (check (chai-test:contains? (car (questions)) "A subagent asks"))
  (chai-test:waiting-for (lambda () (and (agent) (pair? (agents:children (agent))) (eq? (agents:status (agent)) (agents:status-name waiting)))))
  (check-equal? '("Scout") (map agents:title (agents:children (agent))))
  (check-equal? 1 (length (agents:all)))
  (agents:open (agent))
  (test-user:press! "TAB")
  (test-user:type! "north")
  (test-user:press! "RET")
  (chai-test:waiting-for (lambda () (null? (questions))))
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "From the subagent Scout"))))

(test "the call's line opens the subagent as a chat of its own, in which the user writes"
  (chat/conversation:show! s)
  (let ([b (chat/conversation:buffer s)])
    (chat-test:at! b "subagent ")
    (test-user:press! "RET"))
  (chai-test:waiting-for (lambda () (not (eq? (chat-test:current) s))))
  (let ([c (chat-test:current)])
    (check (eq? c (child)))
    (check (chai-test:contains? (chai-test:shown c) "A subagent of"))
    (check (chai-test:contains? (chai-test:shown c) "child done"))
    (chai-test:ask-and-wait! c "and you?")
    (check (chai-test:contains? (chai-test:shown c) "You said: and you?"))
    (test-runner:wait-until (lambda () (test-user:settle) (= 1 (length (agents:all)))) (lambda () (map agents:title (agents:all))))
    (check-equal? '("Scout") (map agents:title (agents:children (agent))))
    (test-user:click-element! (car (test-user:elements (car (test-user:elements (test-user:screen) "chat-place")) "ui-button")))
    (chai-test:waiting-for (lambda () (eq? (chat-test:current) s)))))

(test "the block of subagents opens the same chat"
  (chai-test:waiting-for (lambda () (pair? (chai-test:texts "chat-subagent-title"))))
  (test-user:click-element! (car (test-user:elements (test-user:screen) "chat-subagent")))
  (chai-test:waiting-for (lambda () (eq? (chat-test:current) (child)))))
