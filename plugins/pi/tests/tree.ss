#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-pi) (agents) (pi client) (pi) (chat conversation) (chat source) (tables) (json) (pi-test))

(define home (getenv "HOME"))

(define chat (pi-test:started home))

(define f (pi-test:fake chat))

(define s (tables:ref chat/source:sources 'pi:source #f))

(define (entry! id parent message) (test-pi:append-entry! f (test-pi:entry id parent message)))

(define (note! type id parent . fields)
  (test-pi:append-entry! f (append `(("type" . ,type) ("id" . ,id) ("parentId" . ,parent) ("timestamp" . "2026-11-17T12:00:01.000Z")) fields)))

(define (nodes)
  (let-values ([(nodes current) ((chat/source:tree-nodes s) chat)])
    (cons current
      (map (lambda (n) (list (chat/source:node-id n) (chat/source:node-parent n) (chat/source:node-kind-of n) (chat/source:node-text n) (chat/source:node-ended n)))
           nodes))))

(define (labels)
  (let-values ([(nodes current) ((chat/source:tree-nodes s) chat)])
    (filter cdr (map (lambda (n) (cons (chat/source:node-id n) (chat/source:node-label n))) nodes))))

(define (sent) (map (lambda (r) (cdr (assoc "message" r))) (filter (lambda (r) (equal? (cdr (assoc "type" r)) "prompt")) (test-pi:requests f))))

(define (refused thunk)
  (pi-test:outcome
    (spawn-task
      (lambda (restore)
        (guard (c [(chat/source:refused-after-move? c) (list 'after-the-move (condition-message c))]
                  [(chat/source:refused? c) (list 'by-the-source (condition-message c))]
                  [(pi/client:refused? c) (list 'refused (condition-message c))])
          (thunk))))))

(define (notices) (map test-user:element-text (test-user:elements (test-user:screen) "chat-notice")))

(note! "thinking_level_change" "think" 'null '("thinkingLevel" . "high"))
(entry! "m1" "think" (test-pi:user-message "fix\nthe  login"))
(entry! "r1" "m1" (test-pi:assistant-message "toolUse" (test-pi:tool-block "c1" "read" '(("path" . "src/login.ts")))))
(entry! "t1" "r1" (test-pi:tool-result "c1" "read" "a page" #f))
(entry! "r2" "t1" (test-pi:assistant-message "stop" (test-pi:text-block "Fixed")))
(entry! "m2" "r2" (test-pi:user-message "make it last"))
(entry! "r3" "m2" (test-pi:assistant-message "aborted"))
(entry! "sh" "r3" '(("role" . "bashExecution") ("command" . "ls") ("output" . "x") ("exitCode" . 0)))

(test "a Pi session's tree has every entry with what it says, tools by their name and main argument, and the entry Pi is at"
  (check-equal?
    `("sh"
      ("think" #f other "[thinking: high]" #f)
      ("m1" "think" message "fix the login" #f)
      ("r1" "m1" reply "" #f)
      ("t1" "r1" tool "[read: src/login.ts]" #f)
      ("r2" "t1" reply "Fixed" ,(agents:outcome finished))
      ("m2" "r2" message "make it last" #f)
      ("r3" "m2" reply "" ,(agents:outcome cancelled))
      ("sh" "r3" note "[bash: ls]" #f))
    (nodes)))

(test "the branch through an entry is drawn as the session's own, and each item names its entry"
  (check-equal? '("m1" "r1" "r2") (map (lambda (i) ((chat/source:tree-node-of s) chat i)) ((chat/source:tree-items-at s) chat "r2")))
  (check-equal? '(refused "the session has no such place") (refused (lambda () ((chat/source:tree-items-at s) chat "gone"))))
  (check (eq? (car (pi/client:chat-transcript chat)) (car ((chat/source:tree-items-at s) chat "r2")))))

(test "a message goes to another place in two steps, the move first, and the transcript is that branch's"
  ((chat/source:tree-send-from! s) chat "m2" "make it end" #f "sh")
  (check-equal? 2 (length (sent)))
  (check-equal? '(("action" . "move") ("id" . "m2") ("from" . "sh") ("summarize" . #f) ("note" . #f))
    (let ([command (car (sent))]) (string->json (substring command (string-length "/tuna-tree ") (string-length command)))))
  (check-equal? "make it end" (cadr (sent)))
  (check-equal? '("m1" "r1" "r2") (map pi/client:item-entry-id (pi/client:chat-transcript chat)))
  (check-equal? "r2" (car (nodes))))

(test "a move alone tells the model nothing, and with a summary the session is at it"
  (let ([before (length (sent))])
    ((chat/source:tree-send-from! s) chat "r3" #f "Mind the tests" "r2")
    (check-equal? (+ before 1) (length (sent)))
    (check-equal? "branch_summary-8" (car (nodes)))
    (check-equal? '("branch_summary-8" "r3" summary "[branch summary] what was left" #f) (car (reverse (nodes))))))

(test "a move from a place the session has left is refused and nothing is sent"
  (let ([before (length (sent))])
    (check-equal? '(refused "the session has gone on since") (refused (lambda () ((chat/source:tree-send-from! s) chat "m1" "again" #f "sh"))))
    (check-equal? (+ before 1) (length (sent)))
    (check-equal? "branch_summary-8" (car (nodes)))))

(test "a command of Pi's terminal is refused before the move"
  (let ([before (length (sent))])
    (check-equal? 'by-the-source (car (refused (lambda () ((chat/source:tree-send-from! s) chat "m1" "/settings" #f "branch_summary-8")))))
    (check-equal? 'by-the-source (car (refused (lambda () ((chat/source:prompt-send! s) chat "/tuna-tree {}")))))
    (check-equal? before (length (sent)))))

(test "when Pi has moved and refuses the message, the refusal says so"
  (test-pi:answer! f "prompt" #f)
  (test-pi:hold! f "prompt")
  (let ([t (spawn-task (lambda (restore)
                         (guard (c [(chat/source:refused-after-move? c) (condition-message c)])
                           ((chat/source:tree-send-from! s) chat "r2" "again" #f "branch_summary-8"))))])
    (test-pi:respond! f (test-pi:take-held! f "prompt") '(("disposition" . "handled")))
    (test-pi:refuse! f (test-pi:take-held! f "prompt") "No model")
    (check-equal? "No model" (test-runner:join t)))
  (test-pi:answer! f "prompt" #f))

(test "a move alone without a summary is noted, so a Pi started anew stays there"
  ((chat/source:tree-send-from! s) chat "m2" #f #f (car (nodes)))
  (check-equal? '("custom-9" "r2" other "[tuna-tree]" #f) (car (reverse (nodes))))
  (check-equal? "custom-9" (car (nodes)))
  (check-equal? '("m1" "r1" "r2") (map pi/client:item-entry-id (pi/client:chat-transcript chat))))

(test "entries told before the session changed are not taken for the new one's"
  (test-pi:hold! f "get_entries")
  (let ([read (spawn-task (lambda (restore) (car (nodes))))])
    (let ([before (test-pi:take-held! f "get_entries")])
      (test-pi:answer! f "get_entries" #f)
      (pi/client:new-session! chat)
      (test-pi:respond! f before `(("entries" . ,(vector (test-pi:entry "late" "sh" (test-pi:user-message "late")))) ("leafId" . "late")))
      (check-equal? "custom-9" (test-runner:join read))
      (test-runner:wait-until (lambda () (pair? (pi/client:chat-transcript chat))))
      (check-equal? "custom-9" (car (nodes)))
      (check-equal? '("m1" "r1" "r2") (map pi/client:item-entry-id (pi/client:chat-transcript chat))))))

(test "nor when the new one stands at an entry of the same name"
  (test-pi:hold! f "get_entries")
  (let* ([read (spawn-task (lambda (restore) (car (nodes))))] [before (test-pi:take-held! f "get_entries")])
    (test-pi:answer! f "get_entries" #f)
    (pi/client:new-session! chat)
    (test-runner:wait-until (lambda () (equal? "custom-9" ((eval-in-module '%chat-cursor '(pi client)) chat))))
    (test-pi:respond! f before `(("entries" . ,(vector (test-pi:entry "late" "sh" (test-pi:user-message "late")))) ("leafId" . "late")))
    (check-equal? "custom-9" (test-runner:join read))))

(test "after an extension's message Pi goes to a copy of it, since it goes before the message itself"
  (note! "custom_message" "note" "r2" '("customType" . "task") '("content" . "the task ended") '("display" . #t))
  (entry! "m9" "r2" (test-pi:user-message "Other"))
  ((chat/source:tree-send-from! s) chat "note" #f #f "m9")
  (let ([current (car (reverse (nodes)))])
    (check-equal? '("r2" note "the task ended") (list-head (cdr current) 3))
    (check-equal? (car current) (car (nodes)))
    (check (not (equal? "note" (car current))))))

(test "a Pi that says it compacts and tells of no end, as while a summary is made, is asked until it rests"
  (test-pi:set-state! f '(("isCompacting" . #t)))
  (test-pi:say! f (test-pi:event "agent_settled" '("aborted" . #f)))
  (test-runner:wait-until (lambda () (eq? 'compacting (pi/client:chat-activity chat))))
  (test-pi:set-state! f '())
  (test-runner:wait-until (lambda () (eq? 'idle (pi/client:chat-activity chat)))))

(test "while a summary is made Pi compacts, and another move or label is refused"
  (test-pi:hold! f "prompt")
  (let ([move (spawn-task (lambda (restore) ((chat/source:tree-send-from! s) chat "m1" #f #t (car (nodes)))))])
    (let ([request (test-pi:take-held! f "prompt")])
      (check-equal? 'compacting (pi/client:chat-activity chat))
      (check-equal? '(refused "it is moving or labelling already") (refused (lambda () ((chat/source:tree-label! s) chat "r2" "works"))))
      (test-pi:respond! f request '(("disposition" . "handled")))
      (test-runner:join move)
      (test-runner:wait-until (lambda () (eq? 'idle (pi/client:chat-activity chat))))))
  (test-pi:answer! f "prompt" #f))

(test "a label is given, changed and removed"
  ((chat/source:tree-label! s) chat "r2" "works")
  (check-equal? '(("r2" . "works")) (labels))
  ((chat/source:tree-label! s) chat "r2" "done")
  (check-equal? '(("r2" . "done")) (labels))
  ((chat/source:tree-label! s) chat "r2" #f)
  (check-equal? '() (labels)))

(test "Tuna's command in Pi is in no list of commands, and typing it is no way to it"
  (check-equal? '() (pi/client:chat-commands chat)))

(test "a Pi that runs without the extension is told nothing; the chat says so and offers its restart"
  (test-pi:answer! f "get_commands" (lambda (r) '(("commands" . #()))))
  (chat/conversation:show! chat)
  (let ([before (length (sent))])
    (check-equal? '(refused "this Pi runs without Tuna's extension, which moves and labels") (refused (lambda () ((chat/source:tree-label! s) chat "r2" "works"))))
    (check-equal? before (length (sent))))
  (test-user:settle)
  (check-equal? '("An earlier Tuna started this Pi, so it cannot move in its tree or label it until it starts again; the session is kept. Restart Pi")
    (notices))
  (check (pi/client:tree-needs-restart? chat))
  (pi/client:restart! chat)
  (test-user:settle)
  (check (not (pi/client:tree-needs-restart? chat)))
  (check-equal? '() (notices)))
