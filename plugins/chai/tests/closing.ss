#!tuna
(import (tuna) (test) (test-user) (test-runner) (chai-test) (chai client) (chai records) (chai) (chat) (chat conversation) (chat-test)
        (agents) (buffers) (options) (buffer-picker))

(define (home . names) (apply string-append (getenv "HOME") (map (lambda (n) (string-append "/" n)) names)))

;; A tool whose subagent begins a moment after its call has ended, as one
;; does that is beginning while its agent's chat is closed.
(chai-test:write-file! (home ".config/chai/lib/late-child.sls")
  "#!chai
(plugin late-child)
(import (chai) (sessions) (tools) (timers))

(tools:add! \"late\" \"Starts an agent in a moment.\" '((\"task\" \"string\" \"Its task\"))
  (lambda (call)
    (let* ([s (tools:call-session call)] [child (string-append (sessions:id s) \"-late\")]
           [task (tools:argument call \"task\")])
      (spawn-task
        (lambda (restore)
          (timers:sleep 1)
          (sessions:create! child `((\"parent\" . ,(sessions:id s)) (\"folder\" . ,(sessions:about s \"folder\")) (\"title\" . \"Late\")))
          (sessions:send! child \"late-child:task\" \"the parent\" task)))
      \"It begins.\")))
")

(chai-test:serve! "(import (late-child))")

(define sleeping (chai-test:script "slept" (list (chai-test:tool "bash" "command" "sleep 60"))))

(define (busy? id)
  (let ([e (chai-test:listed id)])
    (and e (cdr (assoc "busy" e)) #t)))

(define (with-subagent title task)
  (let ([s (chai-test:started)])
    (chai-test:say! (chai-test:script "waiting" (list (chai-test:tool "subagent" "title" title "task" task))))
    (chai-test:waiting-for (lambda () (and (pair? (chai/client:session-children s)) (chai/client:session-busy? (car (chai/client:session-children s))))))
    s))

(define (row title)
  (find (lambda (r) (equal? (test-user:element-text (car (test-user:elements r "chat-subagent-title"))) title))
        (test-user:elements (test-user:screen) "chat-subagent")))

(define (open-subagent! s . titles)
  (chai-test:waiting-for (lambda () (chat/conversation:agent-of s)))
  (let below ([a (chat/conversation:agent-of s)] [titles titles])
    (cond
      [(null? titles) (agents:open a)]
      [else
       (chai-test:waiting-for (lambda () (find (lambda (c) (equal? (agents:title c) (car titles))) (agents:children a))))
       (below (find (lambda (c) (equal? (agents:title c) (car titles))) (agents:children a)) (cdr titles))]))
  (test-user:settle))

(define (kill-chat!)
  (test-user:press! "C-x k")
  (test-user:press! "RET")
  (test-user:settle))

(define (every-agent)
  (let all ([agents (agents:all)])
    (apply append (map (lambda (a) (cons a (all (agents:children a)))) agents))))

(define (times title) (length (filter (lambda (a) (equal? (agents:title a) title)) (every-agent))))

(test "closing the chat of a subagent closes the view alone, and asks nothing"
  (let* ([s (with-subagent "Sleeper" sleeping)] [child (car (chai/client:session-children s))] [id (chai/client:session-id child)])
    (open-subagent! s "Sleeper")
    (chai-test:waiting-for (lambda () (eq? (chat-test:current) child)))
    (kill-chat!)
    (check-equal? #f (chat-test:asking))
    (chai-test:waiting-for (lambda () (not (memq child (chai/client:chats)))))
    (chai-test:seconds-pass 2)
    (check (busy? id))
    (check (chai/client:session-busy? child))
    ;; The chat at the top stops it, shown or not.
    (chat/conversation:show! s)
    (open-subagent! s "Sleeper")
    (chai/client:close! s)
    (chai-test:waiting-for (lambda () (not (busy? id))) (lambda () (chai-test:listed id)))
    (chai/client:close! child)))

(test "a subagent that is only beginning as its agent's chat is closed is stopped when it begins"
  (let* ([s (chai-test:started)] [id (string-append (chai/client:session-id s) "-late")])
    (chai-test:ask-and-wait! s (chai-test:script "started" (list (chai-test:tool "late" "task" sleeping))))
    (check (not (chai-test:listed id)))
    (chai/client:close! s)
    (chai-test:waiting-for (lambda () (chai-test:listed id)))
    (chai-test:seconds-pass 5)
    (check (not (busy? id)))))

(test "a subagent's subagent is listed once, below the chat at the top, and its chat goes back there"
  (let* ([deep sleeping]
         [s (with-subagent "Middle" (chai-test:script "middle done" (list (chai-test:tool "subagent" "title" "Deepest" "task" deep))))])
    (chai-test:waiting-for (lambda () (row "Deepest")))
    (test-user:click-element! (row "Deepest"))
    (chai-test:waiting-for (lambda () (not (eq? (chat-test:current) s))))
    (check (chai-test:contains? (chai-test:shown (chat-test:current)) "A subagent of"))
    (chai-test:waiting-for (lambda () (= 1 (times "Deepest"))) (lambda () (map agents:title (every-agent))))
    (test-user:click-element! (car (test-user:elements (car (test-user:elements (test-user:screen) "chat-place")) "ui-button")))
    (chai-test:waiting-for (lambda () (eq? (chat-test:current) s)))
    (chai/client:close! s)))

(test "a chat closed while Chai is not there is stopped when it is"
  (let* ([s (chai-test:started)] [id (chai/client:session-id s)])
    (chai-test:say! sleeping)
    (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "· running")))
    (options:set! chai/client:command (list "no-such-chai"))
    (chai-test:stop-chai!)
    (chai-test:waiting-for (lambda () (chai/client:trouble)))
    (chai/client:close! s)
    (options:set! chai/client:command (list (chai-test:program)))
    (chai/client:connect!)
    (chai-test:waiting-for (lambda () (chai/client:connected?)) (lambda () (list (chai/client:connected?) (chai/client:trouble))))
    (chai-test:waiting-for (lambda () (not (busy? id))) (lambda () (chai-test:listed id)))))
