#!tuna
(import (tuna) (test) (test-runner) (tables) (ask) (options) (ending) (commands) (hooks) (processes) (jsonrpc) (acp client) (acp-test) (acp-test fake))

(acp-test:use-fake!)

(define home (getenv "HOME"))

(define changed '())

(hooks:add! acp/client:session-changed (lambda (s) (unless (memq s changed) (set! changed (cons s changed)))))

(define (announced id . fields) (list 'tell #f (cons* '("sessionUpdate" . "subagent_update") (cons "sessionId" id) fields)))

(define (below parent id . fields) (list 'tell parent (cons* '("sessionUpdate" . "subagent_update") (cons "sessionId" id) fields)))

(define (state name . fields) (cons "state" (cons (cons "state" name) fields)))

(define running (state "running"))

(define (ended reason . fields) (apply state "idle" (cons "stopReason" reason) fields))

(define (says id text)
  (list 'tell id (list '("sessionUpdate" . "agent_message_chunk") '("messageId" . "m") (cons "content" (list '("type" . "text") (cons "text" text))))))

(define (script . steps) (format "~{~s~^ ~}" steps))

(define (turn! s . steps) (acp-test:turn! s (apply script steps)))

(define (described s)
  (list (acp/client:session-id s) (acp/client:session-title s) (acp/client:session-activity s) (acp/client:session-last-stop s) (map described (acp/client:session-subagents s))))

(define (subagents-are! expected s) (test-runner:wait-for-value expected (lambda () (map described (acp/client:session-subagents s)))))

(define s (acp-test:started home))

(define (subagent id)
  (let look ([below (acp/client:session-subagents s)])
    (exists (lambda (c) (or (and (equal? id (acp/client:session-id c)) c) (look (acp/client:session-subagents c)))) below)))

(test "acp says that it understands subagents"
  (let ([m (find (lambda (m) (equal? "initialize" (cdr (assoc "method" m)))) (acp-test/fake:received (acp-test:agent-pid s)))])
    (check-equal? '("subagents") (assoc "subagents" (cdr (assoc "clientCapabilities" (cdr (assoc "params" m))))))))

(test "a session's subagents, to any depth, each with its title, folder, activity and conversation; acp/client:sessions holds none of them"
  (turn! s (announced "a" '("title" . "Review") '("cwd" . "/work/tree") running) (below "a" "b" running)
    (below "b" "c" '("title" . "Tests") (state "requires_action")) (announced "d") (says "c" "Looking"))
  (check-equal? '(("a" "Review" working #f (("b" #f working #f (("c" "Tests" waiting #f ()))))) ("d" #f unknown #f ()))
    (map described (acp/client:session-subagents s)))
  (check-equal? (list "/work/tree" "/work/tree" home) (map (lambda (id) (acp/client:session-directory (subagent id))) '("a" "c" "d")))
  (check-equal? '((reply "Looking")) (acp-test:transcript (subagent "c")))
  (check-equal? '(user subagent subagent) (map car (acp-test:transcript s)))
  (check-equal? (list s) (acp/client:sessions))
  (check-equal? (list s) changed)
  (check-equal? (list #f s (subagent "b")) (map acp/client:session-parent (list s (subagent "a") (subagent "c")))))

(test "each update is a patch: a field left out stays, null clears it, a state is replaced whole"
  (turn! s (announced "a" running) (says "a" "Mine"))
  (check-equal? '("Review" "/work/tree") (list (acp/client:session-title (subagent "a")) (acp/client:session-directory (subagent "a"))))
  (turn! s (announced "a" '("title" . null) '("cwd" . null) '("state" . null)))
  (check-equal? (list #f home 'unknown) (list (acp/client:session-title (subagent "a")) (acp/client:session-directory (subagent "a")) (acp/client:session-activity (subagent "a"))))
  (turn! s (announced "a" '("title" . "Again") running) '(tell "a" (("sessionUpdate" . "session_info_update") ("title" . "Its own"))))
  (check-equal? "Again" (acp/client:session-title (subagent "a")))
  (turn! s (announced "a" '("title" . null)))
  (check-equal? "Its own" (acp/client:session-title (subagent "a"))))

(test "a subagent keeps its parent, and no session is its own subagent or its parent's"
  (turn! s (announced "a" running) (announced "c" '("title" . "Moved")) (below "a" "a" '("title" . "Loop"))
    (below "c" "a" '("title" . "Loop")) (below "a" (acp/client:session-id s) '("title" . "Loop")) '(tell "never-announced" (("sessionUpdate" . "subagent_update") ("sessionId" . "x"))))
  (check-equal? '("a" "b" "c") (let ids ([s s]) (apply append (map (lambda (c) (cons (acp/client:session-id c) (ids c))) (acp/client:session-subagents s)))))
  (check-equal? "Tests" (acp/client:session-title (subagent "c"))))

(test "the end of a subagent's work: its reason, when, and the agent's words for a failure; no reason or one not known ends nothing for sure"
  (let ([before (current-time 'time-utc)])
    (define (end-of . fields)
      (turn! s (announced "e" running) (announced "e" (cons "state" (cons '("state" . "idle") fields))))
      (let ([c (subagent "e")])
        (list (acp/client:session-activity c) (acp/client:session-last-stop c)
              (let ([at (acp/client:session-stopped-at c)]) (and at (time<=? before at) (time<=? at (current-time 'time-utc)))))))
    (check-equal? '((idle end-turn #t) (idle cancelled #t) (idle refusal #t) (idle #f #f) (idle #f #f) (idle #f #f))
      (map (lambda (fields) (apply end-of fields))
        '((("stopReason" . "end_turn")) (("stopReason" . "cancelled")) (("stopReason" . "refusal")) () (("stopReason" . null)) (("stopReason" . "_paused")))))
    (check-equal? '(idle error #t) (end-of '("stopReason" . "error") '("error" . (("code" . -32000) ("message" . "No key")))))
    (check-equal? '((notice error "No key")) (acp-test:transcript (subagent "e")))
    (check-equal? '(idle error #t) (end-of '("stopReason" . "error")))
    (check-equal? '(notice error "It gave no reason") (cadr (acp-test:transcript (subagent "e"))))))

(test "an end told again is the same end"
  (turn! s (announced "e" running) (announced "e" (ended "end_turn"))
    (list 'later "again" (announced "e" '("title" . "Named") (ended "end_turn"))))
  (let ([at (acp/client:session-stopped-at (subagent "e"))])
    (acp-test/fake:open-gate! "again")
    (test-runner:wait-until (lambda () (equal? "Named" (acp/client:session-title (subagent "e")))))
    (check (eq? at (acp/client:session-stopped-at (subagent "e"))))))

(test "a subagent that has nothing to do leaves the list as your next turn starts; one at work stays, its agents above it too, and one given more work comes back"
  (turn! s (announced "a" (ended "end_turn")) (below "a" "b" (ended "end_turn")) (below "b" "c" running) (announced "d" (state "unknown"))
    (announced "e" running) (announced "e" (ended "end_turn")) (announced "f" (ended "cancelled")))
  (check-equal? '("a" "d" "e" "f") (map acp/client:session-id (acp/client:session-subagents s)))
  (turn! s (says "c" "Still at it"))
  (check-equal? '(("a" ("b" ("c")))) (map (lambda (c) (let ids ([c c]) (cons (acp/client:session-id c) (map ids (acp/client:session-subagents c))))) (acp/client:session-subagents s)))
  (turn! s (below "b" "c" (ended "end_turn")) (announced "e" running))
  (check-equal? '("a" "e") (map acp/client:session-id (acp/client:session-subagents s)))
  (turn! s (announced "e" (ended "end_turn")))
  (turn! s '(say "m" "Nobody"))
  (check-equal? '() (acp/client:session-subagents s)))

(test "a subagent works on after its agent's turn, and a quit asks about it"
  (let ([process (jsonrpc:connection-process (acp/client:session-connection s))] [asked '()])
    (define (questions-at-exit)
      (set! asked '())
      (options:with ([ending:confirm-exit? #f] [ask:yes-or-no-reader (lambda (q) (set! asked (cons q asked)) #f)]
                     [ask:y-or-n-reader (lambda (q) (set! asked (cons q asked)) #f)])
        (commands:run ending:exit-tuna))
      asked)
    (turn! s (announced "o" '("title" . "Outliving") running) (list 'later "over" (says "o" "Found it") (announced "o" (ended "end_turn"))))
    (check-equal? '(idle #f working) (list (acp/client:session-activity s) (acp/client:session-working? s) (acp/client:session-activity (subagent "o"))))
    (check-equal? #t (processes:query-on-exit? process))
    (check-equal? '("Active processes exist; kill them and exit anyway? ") (questions-at-exit))
    (acp-test/fake:open-gate! "over")
    (subagents-are! '(("o" "Outliving" idle end-turn ())) s)
    (check-equal? '((reply "Found it")) (acp-test:transcript (subagent "o")))
    (check-equal? #f (processes:query-on-exit? process))))

(define (answers) (acp-test/fake:answers (acp-test:agent-pid s)))

(define (waiting) (map (lambda (p) (acp/client:tool-call-title (acp/client:permission-tool-call p))) (acp/client:waiting-questions s)))

(define (waiting-is! titles) (test-runner:wait-for-value titles waiting))

(define (answer! p kind) (acp/client:answer-permission! (acp/client:question-session p) p (and kind (acp-test:option-of p kind))))

(test "subagents ask at once for calls of one id, each with its own call; the answers reach the ones that asked, in any order"
  (turn! s (announced "a" running) (below "a" "b" running)
    '(tell "a" (("sessionUpdate" . "tool_call") ("toolCallId" . "call-1") ("title" . "Run the tests") ("kind" . "execute") ("rawInput" . (("command" . "make test")))))
    '(subagent-asks "a" "call-1" "Run the tests" () (("command" . "make test"))))
  (waiting-is! '("Run the tests"))
  (turn! s '(subagent-asks "b" "call-1" "Drop the table" () ()))
  (waiting-is! '("Run the tests" "Drop the table"))
  (let-values ([(p q) (apply values (acp/client:waiting-questions s))])
    (check-equal? (list (subagent "a") (subagent "b")) (map acp/client:question-session (list p q)))
    (check (not (equal? (acp/client:question-id p) (acp/client:question-id q))))
    (check-equal? '(idle waiting waiting ()) (append (map acp/client:session-activity (list s (subagent "a") (subagent "b"))) (list (acp/client:session-questions s))))
    (acp/client:answer-permission! s q (acp-test:option-of q (acp/client:permission-kind allow-once)))
    (check-equal? 2 (length (waiting)))
    (answer! q (acp/client:permission-kind reject-once))
    (test-runner:wait-for-value '("call-1 reject") answers)
    (check-equal? '(waiting working) (map acp/client:session-activity (list (subagent "a") (subagent "b"))))
    (answer! p (acp/client:permission-kind allow-always))
    (test-runner:wait-for-value '("call-1 reject" "call-1 allow-always") answers)
    (check-equal? '() (waiting))))

(test "a responder hears of a subagent's permission, with the subagent"
  (let ([heard #f])
    (define (allow asker p) (set! heard asker) (acp-test:option-of p (acp/client:permission-kind allow-once)))
    (hooks:add! acp/client:permission-responders allow)
    (turn! s '(subagent-asks "a" "call-2" "echo ok" () ()))
    (test-runner:wait-for-value "call-2 allow-once" (lambda () (car (reverse (answers)))))
    (hooks:remove! acp/client:permission-responders allow)
    (check-equal? '("a" ()) (list (acp/client:session-id heard) (waiting)))))

(test "cancelling the turn leaves a subagent's question; it is answered cancelled once the agent says that its work was cancelled, and not when the work ended otherwise"
  (acp/client:send! s (script (announced "a" running) (announced "g" running) '(subagent-asks "a" "call-3" "one" () ()) (list 'later "stopped" (announced "g" (ended "end_turn")) (announced "a" (ended "cancelled"))) '(gate "never")))
  (waiting-is! '("one"))
  (acp-test:in-task (lambda () (acp/client:cancel! s)))
  (acp-test:idle s)
  (check-equal? '("one") (waiting))
  (turn! s '(subagent-asks "g" "call-4" "two" () ()))
  (waiting-is! '("one" "two"))
  (acp-test/fake:open-gate! "stopped")
  (waiting-is! '("two"))
  (test-runner:wait-for-value "call-3 cancelled" (lambda () (car (reverse (answers)))))
  (check-equal? '(cancelled end-turn) (map (lambda (id) (acp/client:session-last-stop (subagent id))) '("a" "g")))
  (check-equal? 'waiting (acp/client:session-activity (subagent "g")))
  (answer! (car (acp/client:waiting-questions s)) #f))

(test "a subagent takes nothing from you but answers"
  (turn! s (announced "a" running))
  (let ([a (subagent "a")] [sent (length (acp-test/fake:received (acp-test:agent-pid s)))])
    (for-each
      (lambda (tell!)
        (check-equal? '(refused "a subagent of Fake takes nothing from you") (acp-test:outcome (acp-test:in-task (lambda () (tell! a))))))
      (list (lambda (a) (acp/client:send! a "Hi")) (lambda (a) (acp/client:follow-up! a "Hi")) (lambda (a) (acp/client:send-now! a "Hi")) acp/client:restart!
            (lambda (a) (acp/client:set-mode! a (acp/client:session-mode s))) acp/client:fork! acp/client:cancel! acp/client:take-queue!))
    (acp/client:close! a)
    (check-equal? (list 'working sent) (list (acp/client:session-activity a) (length (acp-test/fake:received (acp-test:agent-pid s)))))))

(test "a tool call that a subagent's session ran is told of with the subagent"
  (let ([heard '()])
    (define (hear! s call) (set! heard (cons (list (acp/client:session-id s) (acp/client:tool-call-id call)) heard)))
    (hooks:add! acp/client:tool-call-ended hear!)
    (turn! s '(tell "a" (("sessionUpdate" . "tool_call") ("toolCallId" . "t") ("title" . "Edit") ("status" . "in_progress")))
      '(tell "a" (("sessionUpdate" . "tool_call_update") ("toolCallId" . "t") ("status" . "completed"))))
    (hooks:remove! acp/client:tool-call-ended hear!)
    (check-equal? '(("a" "t")) heard)))

(test "what a subagent is told is a message in its own conversation; no other message between sessions changes one, and nothing is reported"
  (turn! s (says "a" "Before"))
  (check-equal? '()
    (test-runner:reports-during
      (lambda ()
        (turn! s '(tell #f (("sessionUpdate" . "session_message") ("messageId" . "x") ("recipientSessionId" . "a") ("content" . #((("type" . "text") ("text" . "Look here"))))))
          '(tell #f (("sessionUpdate" . "session_message_chunk") ("messageId" . "x") ("content" . (("type" . "text") ("text" . "and there")))))
          '(tell "a" (("sessionUpdate" . "session_message") ("messageId" . "y") ("senderSessionId" . "s") ("content" . #((("type" . "text") ("text" . "Look here"))))))))))
  (check-equal? 'user (car (car (reverse (acp-test:transcript s)))))
  (check-equal? '(reply "Before") (car (reverse (acp-test:transcript (subagent "a")))))
  (let ([message '(("sessionUpdate" . "session_message") ("messageId" . "call-1") ("senderSessionId" . "s") ("recipientSessionId" . "a")
                   ("content" . #((("type" . "text") ("text" . "Look in the lexer")))))]
        [before (length (acp-test:transcript s))])
    (turn! s (list 'tell #f message) (list 'tell "a" message)
      '(tell "a" (("sessionUpdate" . "session_message") ("messageId" . "call-1:reply") ("senderSessionId" . "a") ("recipientSessionId" . "s")
                  ("content" . #((("type" . "text") ("text" . "All is well")))))))
    (check-equal? '(user "Look in the lexer") (car (reverse (acp-test:transcript (subagent "a")))))
    (check-equal? (+ before 1) (length (acp-test:transcript s)))))

(test "once the connection has ended no subagent works or asks, and its last end is as it was; a restart starts with none"
  (turn! s (announced "a" running) (announced "e" running) (announced "e" (ended "end_turn")) '(subagent-asks "a" "call-5" "last" () ()))
  (waiting-is! '("last"))
  (let ([at (acp/client:session-stopped-at (subagent "e"))])
    (acp-test/fake:kill! (acp-test:agent-pid s))
    (test-runner:wait-until (acp-test:activity-is? s 'exited))
    (check-equal? '("a" "e") (list-sort string<? (map acp/client:session-id (filter (lambda (c) (member (acp/client:session-id c) '("a" "e"))) (acp/client:session-subagents s)))))
    (check-equal? '(exited exited) (map (lambda (id) (acp/client:session-activity (subagent id))) '("a" "e")))
    (check-equal? (list 'end-turn at #f) (list (acp/client:session-last-stop (subagent "e")) (acp/client:session-stopped-at (subagent "e")) (acp/client:session-last-stop (subagent "a"))))
    (check-equal? '() (waiting)))
  (acp/client:restart! s)
  (check-equal? '() (acp/client:session-subagents s))
  (acp-test:idle s)
  (check-equal? '() (acp/client:session-subagents s)))

(test "the history a load replays lists no subagent; those the agent then says are at work are listed, below the ones above them, and an idle one has ended nothing"
  (let ([l (acp-test:started home)] [ended-calls 0])
    (define (count! s call) (set! ended-calls (+ ended-calls 1)))
    (turn! l (announced "h1" '("title" . "Lead") running) (below "h1" "h2" running) (announced "h3" running) (announced "h3" (ended "end_turn"))
      '(tell "h2" (("sessionUpdate" . "tool_call") ("toolCallId" . "t") ("title" . "Edit") ("status" . "in_progress")))
      '(tell "h2" (("sessionUpdate" . "tool_call_update") ("toolCallId" . "t") ("status" . "completed"))))
    (acp/client:close! l)
    (hooks:add! acp/client:tool-call-ended count!)
    (let* ([loaded (acp/client:start 'fake home (acp/client:session-id l))])
      (acp-test:idle loaded)
      (check-equal? '(() 0) (list (acp/client:session-subagents loaded) ended-calls))
      (turn! loaded (cons 'present (cdr (announced "h3" (ended "end_turn")))) (cons 'present (cdr (announced "h1" '("title" . "Leader"))))
        (cons 'present (cdr (below "h1" "h2" running))))
      (acp/client:close! loaded))
    (let ([loaded (acp/client:start 'fake home (acp/client:session-id l))])
      (test-runner:wait-for-value '(("h1" "Leader" unknown #f (("h2" #f working #f ()))))
        (lambda () (map described (acp/client:session-subagents loaded))))
      (check-equal? 0 ended-calls)
      (acp/client:close! loaded))
    (hooks:remove! acp/client:tool-call-ended count!)))

(test "a subagent first told of as idle after a load, though the replay left it out, is not listed and ended nothing; in a turn it did"
  (let ([l (acp-test:started home)] [ids (lambda (s) (map acp/client:session-id (acp/client:session-subagents s)))])
    (turn! l (cons 'present (cdr (announced "old" '("title" . "Old") (ended "end_turn")))) (cons 'present (cdr (announced "busy" running))))
    (acp/client:close! l)
    (let ([loaded (acp/client:start 'fake home (acp/client:session-id l))])
      (test-runner:wait-for-value '("busy") (lambda () (ids loaded)))
      (turn! loaded (announced "quick" (ended "end_turn")))
      (check-equal? '("busy" "quick") (ids loaded))
      (acp/client:close! loaded))))

(test "a session closed answers its subagents' questions as cancelled"
  (let ([other (acp-test:started home)])
    (turn! other (announced "z" running) '(subagent-asks "z" "call-6" "z" () ()))
    (test-runner:wait-until (lambda () (pair? (acp/client:waiting-questions other))))
    (acp/client:close! other)
    (test-runner:wait-for-value '("call-6 cancelled") (lambda () (filter (lambda (a) (equal? a "call-6 cancelled")) (answers))))
    (check-equal? '() (acp/client:waiting-questions other))))

(test "an agent that tells of no subagents has none"
  (tables:set! acp/client:agents 'plain (acp/client:agent "Plain" (acp-test/fake:command) [environment '(("ACP_FAKE_NO_SUBAGENTS" . "1"))]))
  (let ([p (acp/client:start 'plain home)])
    (acp-test:idle p)
    (turn! p (announced "a" running) '(say "m" "Alone"))
    (check-equal? '() (acp/client:session-subagents p))))
