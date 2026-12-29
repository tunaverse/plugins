#!tuna
(import (tuna) (test) (test-user) (test-runner) (hooks) (buffers) (views) (layout) (agents) (modes) (chat) (chat conversation)
        (pi client) (pi) (test-pi) (pi-test chat) (pi-test long))

(define (hold f) (test-pi:hold! f "get_entries"))

(hooks:add! test-pi:fake-started hold)

(define (chat-on session) (find (lambda (c) (equal? session (pi/client:chat-session-id c))) (pi/client:chats)))

(define (buffer-on session) (chat/conversation:buffer (chat-on session)))

(define (fake session) (pi-test/chat:fake (chat-on session)))

(define saved (call-with-input-file "windows" read))

(define (saved-window session)
  (views:find (car (find (lambda (window) (equal? session (cdr window))) saved))))

(define (prompt) (pi-test/chat:prompt-text (chat-on "first-session")))

(define first-name (string-append "*pi: " (path-last (getenv "HOME")) "*"))

(test "opened from the agents list, a loading chat shows in the selected window, in no window's history and not among the buffers to switch to"
  (test-runner:wait-until (lambda () (= 2 (length (pi/client:chats)))))
  (test-runner:wait-until (lambda () (pi/client:chat-process (chat-on "first-session"))))
  (test-user:settle)
  (let ([other (saved-window "second-session")] [agent (chat/conversation:agent-of (chat-on "first-session"))])
    (check (eq? other (layout:selected-view)))
    (agents:open agent)
    (test-user:settle)
    (check (eq? (views:buffer other) (buffer-on "first-session")))
    (check-equal? #f (views:buffer (saved-window "first-session")))
    (check-equal? #f (memq (buffers:name (buffer-on "first-session")) (remp buffers:internal-name? (map buffers:name (buffers:all)))))
    (check-equal? '() (views:previous-buffers other))))

(test "an extension that sets the prompt meanwhile can be undone, and nothing else is there to undo"
  (test-pi:say! (fake "first-session") (test-pi:ui-request "e1" "set_editor_text" '("text" . "/review")))
  (test-runner:wait-until (lambda () (equal? "/review" (prompt))) prompt)
  (check-equal? 'pi:mode (modes:major-mode (buffer-on "first-session")))
  (test-user:press! "C-/")
  (check-equal? "first draft" (prompt)))

(test "told its conversation, it is filled in both windows, and the undo history holds only what was typed"
  (test-pi:respond! (fake "first-session") (test-pi:take-held! (fake "first-session") "get_entries") (pi-test/long:answer "First"))
  (test-runner:wait-until (lambda () (equal? first-name (buffers:name (buffer-on "first-session"))))
    (lambda () (buffers:name (buffer-on "first-session"))))
  (test-user:settle)
  (check (eq? (views:buffer (saved-window "first-session")) (buffer-on "first-session")))
  (check (eq? (views:buffer (saved-window "second-session")) (buffer-on "first-session")))
  (check (pi-test/chat:position-of (buffer-on "first-session") "First question 1"))
  (test-user:type! "Z")
  (test-user:press! "C-/")
  (check-equal? "first draft" (prompt))
  (let ([before (pi-test/chat:shown (chat-on "first-session"))])
    (check-equal? '("no further undo information") (pi-test/chat:press! "C-/"))
    (check-equal? before (pi-test/chat:shown (chat-on "first-session")))))
