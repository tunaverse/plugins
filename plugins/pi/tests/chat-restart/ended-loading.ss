#!tuna
(import (tuna) (test) (test-user) (test-runner) (hooks) (buffers) (views) (agents) (chat) (chat conversation) (pi client) (pi) (test-pi) (pi-test chat))

(define (hold f) (test-pi:hold! f "get_entries"))

(hooks:add! test-pi:fake-started hold)

(define (chat-on session) (find (lambda (c) (equal? session (pi/client:chat-session-id c))) (pi/client:chats)))

(define saved (call-with-input-file "windows" read))

(define (window session) (views:find (car (find (lambda (w) (equal? session (cdr w))) saved))))

;; The buffer a window shows, or #f while it shows none.
(define (shows session) (views:buffer (window session)))

(define first-name (string-append "*pi: " (path-last (getenv "HOME")) "*"))

(test "a chat ended while its conversation is on its way ends, its name is promised no more, and its window shows another buffer"
  (test-runner:wait-until (lambda () (= 2 (length (pi/client:chats)))))
  (test-user:settle)
  (check (buffers:promised? first-name))
  (chat/conversation:end! (chat-on "first-session"))
  (test-user:settle)
  (check-equal? #f (chat-on "first-session"))
  (check-equal? 1 (length (agents:all)))
  (check-equal? 1 (length (filter (lambda (b) (chat/conversation:shown-in b)) (buffers:all))))
  (check-equal? (list #f first-name) (list (buffers:promised? first-name) (buffers:free-name first-name)))
  (check (shows "first-session"))
  (check-equal? #f (shows "second-session")))

(test "a loading chat's buffer killed in one window leaves none waiting for it blank"
  (let ([b (chat/conversation:buffer (chat-on "second-session"))])
    (views:set-buffer! (window "first-session") b)
    (test-user:settle)
    (buffers:kill! b)
    (test-user:settle)
    (check (shows "first-session"))
    (check (shows "second-session"))))
