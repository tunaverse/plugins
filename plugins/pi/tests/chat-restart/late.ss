#!tuna
(import (tuna) (test) (test-runner) (test-user) (timers) (hooks) (buffers) (views) (layout) (chat) (chat conversation) (pi client) (pi) (test-pi)
        (pi-test chat) (pi-test long) (pi-test place))

(define (hold f) (test-pi:hold! f "get_entries"))

(hooks:add! test-pi:fake-started hold)

(define (chat-on session) (find (lambda (c) (equal? session (pi/client:chat-session-id c))) (pi/client:chats)))

(define (buffer-on session) (chat/conversation:buffer (chat-on session)))

(define idled #f)

(define (tell! session name)
  (let ([f (pi-test/chat:fake (chat-on session))])
    (test-pi:respond! f (test-pi:take-held! f "get_entries") (pi-test/long:answer name))
    (test-runner:wait-until (lambda () (not (buffers:internal-name? (buffers:name (buffer-on session))))))))

(test "chats told their conversations after the first idle come with their windows' histories, places, last points and order"
  (test-runner:wait-until (lambda () (= 3 (length (pi/client:chats)))))
  (test-user:settle)
  (timers:set-idle! #t)
  (timers:run-when-idle 2 (lambda () (set! idled #t)))
  (test-runner:wait-until (lambda () idled))
  (timers:set-idle! #f)
  (for-each tell! '("left-session" "middle-session" "shown-session") '("Left" "Middle" "Shown"))
  (test-user:settle)
  (let-values ([(top point order) (apply values (call-with-input-file "left" read))])
    (let ([v (layout:selected-view)] [chats (filter (lambda (n) (not (equal? n "*gone*"))) order)])
      (check-equal? (filter (lambda (n) (member n chats)) (map buffers:name (buffers:all))) chats)
      (check-equal? point (views:last-point (buffer-on "left-session")))
      (check (eq? (views:buffer v) (buffer-on "shown-session")))
      (check-equal? (list (buffer-on "middle-session") (buffer-on "left-session")) (views:previous-buffers v))
      (views:previous-buffer! v)
      (views:previous-buffer! v)
      (test-user:settle)
      (check (eq? (views:buffer v) (buffer-on "left-session")))
      (check-equal? top (pi-test/place:top v)))))
