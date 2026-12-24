#!tuna
(import (tuna) (test) (test-user) (test-runner) (buffers) (views) (modes) (processes) (pi client) (chat) (chat conversation) (pi) (test-pi)
        (pi-test chat))

(define home (getenv "HOME"))

(define chat (pi-test/chat:shown-chat home))

(define f (pi-test/chat:fake chat))

(define b (chat/conversation:buffer chat))

(define ref pi-test/chat:ref)

(test "a Pi chat is a buffer of Pi's mode, named after its folder, and the buffer of Pi's process"
  (check-equal? (string-append "*pi: " (path-last home) "*") (buffers:name b))
  (check-equal? 'pi:mode (modes:major-mode b))
  (check (eq? chat (chat/conversation:conversation-of b)))
  (check (eq? b (processes:buffer (pi/client:chat-process chat))))
  (check (eq? chat (views:call-with-view (pi-test/chat:view) chat/conversation:current))))

(test "RET sends the prompt with pi/client:send!, its text moving at once into pi:prompt-history"
  (test-pi:hold! f "prompt")
  (test-user:type! "Fix it")
  (test-user:press! "RET")
  (let ([r (test-pi:take-held! f "prompt")])
    (check-equal? '("Fix it" "steer") (list (ref r "message") (ref r "streamingBehavior")))
    (check-equal? '("\n" ("Fix it")) (list (pi-test/chat:shown chat) (pi:prompt-history)))
    (test-pi:respond! f r '(("disposition" . "started")))))

(test "M-RET follows up with pi/client:follow-up!, and a text Pi refuses comes back before what was typed since, the chat saying why"
  (test-user:type! "Then")
  (test-user:press! "S-RET")
  (test-user:type! "test")
  (test-user:press! "M-RET")
  (let ([r (test-pi:take-held! f "prompt")])
    (check-equal? '("Then\ntest" "followUp") (list (ref r "message") (ref r "streamingBehavior")))
    (test-user:type! "more")
    (test-pi:refuse! f r "Cannot submit a prompt while compaction is in progress"))
  (test-runner:wait-until (lambda () (equal? "Then\ntest\nmore" (pi-test/chat:prompt-text chat))))
  (test-user:settle)
  (check-equal? '("Pi refused the prompt: Cannot submit a prompt while compaction is in progress") (pi-test/chat:texts "chat-notice"))
  (check-equal? '("Then\ntest" "Fix it") (pi:prompt-history))
  (test-pi:answer! f "prompt" #f))

(test "Pi takes no text into a running turn: C-RET refuses while Pi works, and sends as RET does while it is idle"
  (test-pi:say! f (test-pi:event "agent_start"))
  (test-runner:wait-until (lambda () (pi/client:chat-working? chat)))
  (check-equal? '("Pi takes no text into a running turn") (pi-test/chat:press! "C-RET"))
  (check-equal? "Then\ntest\nmore" (pi-test/chat:prompt-text chat))
  (test-pi:say! f (test-pi:event "agent_settled" '("aborted" . #f)))
  (test-runner:wait-until (lambda () (not (pi/client:chat-working? chat))))
  (test-pi:hold! f "prompt")
  (test-user:press! "C-RET")
  (let ([r (test-pi:take-held! f "prompt")])
    (check-equal? '("Then\ntest\nmore" "steer") (list (ref r "message") (ref r "streamingBehavior")))
    (test-pi:respond! f r '(("disposition" . "started"))))
  (test-pi:answer! f "prompt" #f))

(test "Pi's queue shows under the conversation; M-<up> takes it back, steers first, and C-c C-k stops Pi and does the same"
  (test-pi:answer! f "clear_queue" (lambda (r) '(("steering" . #("a")) ("followUp" . #("b")))))
  (test-pi:say! f (test-pi:event "queue_update" '("steering" . #("a")) '("followUp" . #("b"))))
  (pi-test/chat:wait-for-elements "chat-queued" 2)
  (check-equal? '("Steer a" "Follow-up b") (pi-test/chat:texts "chat-queued"))
  (test-user:press! "M->")
  (test-user:press! "M-<up>")
  (test-runner:wait-until (lambda () (equal? "a\nb" (pi-test/chat:prompt-text chat))))
  (test-user:press! "C-c C-k")
  (test-runner:wait-until (lambda () (equal? "a\nb\na\nb" (pi-test/chat:prompt-text chat))))
  (check-equal? '("clear_queue" "abort_bash" "clear_queue" "abort") (list-tail (test-pi:request-types f) (- (length (test-pi:requests f)) 4))))

(test "an extension may set the prompt's text"
  (test-pi:say! f (test-pi:ui-request "e1" "set_editor_text" '("text" . "/review")))
  (test-runner:wait-until (lambda () (equal? "/review" (pi-test/chat:prompt-text chat)))))

(test "an unsent prompt is kept in pi:drafts by the chat's session, and moves with the chat to another session"
  ;; Drafts are written as the batch that changed the prompt ends.
  (test-runner:wait-for-batch)
  (check-equal? (list (cons (pi/client:chat-session-id chat) "/review")) (pi:drafts))
  (let ([before (pi/client:chat-session-id chat)])
    (test-pi:set-state! f '(("sessionId" . "s-new")))
    (pi/client:new-session! chat)
    (test-runner:wait-until (lambda () (equal? "s-new" (pi/client:chat-session-id chat))))
    (test-user:settle)
    (check-equal? '(#f ("s-new" . "/review")) (list (assoc before (pi:drafts)) (assoc "s-new" (pi:drafts))))))

(test "killing a chat's buffer ends Pi at once and ends the chat"
  (let* ([chat (car (pi/client:chats))] [process (pi/client:chat-process chat)])
    (buffers:kill! (chat/conversation:buffer chat))
    (test-runner:wait-until (lambda () (processes:status process)))
    (check-equal? '(() -1) (list (pi/client:chats) (processes:status process)))))
