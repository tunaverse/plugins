#!tuna
(import (tuna) (test) (test-user) (test-runner) (hooks) (buffers) (chat) (chat conversation) (pi client) (pi) (test-pi) (pi-test chat) (pi-test long))

(define (hold f) (test-pi:hold! f "get_entries"))

(hooks:add! test-pi:fake-started hold)

(define (chat-on session) (find (lambda (c) (equal? session (pi/client:chat-session-id c))) (pi/client:chats)))

(define (waiting? session) (buffers:internal-name? (buffers:name (chat/conversation:buffer (chat-on session)))))

(define (tell! session answer)
  (let ([f (pi-test/chat:fake (chat-on session))])
    (test-pi:respond! f (test-pi:take-held! f "get_entries") answer)))

(test "a chat told after a long one has its name while the long one's history is still being converted"
  (test-runner:wait-until (lambda () (= 2 (length (pi/client:chats)))))
  (test-runner:wait-until (lambda () (for-all pi/client:chat-process (pi/client:chats))))
  (test-user:settle)
  (tell! "first-session" (pi-test/long:answer "First" 1500))
  (test-runner:wait-until (lambda () (not (pi/client:chat-restoring? (chat-on "first-session")))))
  (tell! "second-session" (pi-test/long:answer "Second"))
  (test-runner:wait-until (lambda () (not (waiting? "second-session"))))
  (check (waiting? "first-session"))
  (test-runner:wait-until (lambda () (not (waiting? "first-session")))))
