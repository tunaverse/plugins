#!tuna
(import (tuna) (test) (test-user) (test-runner) (views) (layout) (chat) (chat conversation) (pi client) (pi) (pi-test chat) (pi-test long) (views-test page))

(pi-test/long:save! "shown-session" "Shown")
(pi-test/long:save! "left-session" "Left")

(define (chat-on session) (find (lambda (c) (equal? session (pi/client:chat-session-id c))) (pi/client:chats)))

(define (kept v)
  (let ([keep (views-test/page:prop (views-test/page:view-element (views-test/page:open 200) v) "keep")])
    (and keep (views-test/page:field keep "to"))))

(define (holds? v chat) (eq? (views:buffer v) (chat/conversation:buffer chat)))

(test "a chat left at its bottom is kept at its end, in the window that shows it and in the window that goes back to it"
  (test-runner:wait-until (lambda () (= 2 (length (pi/client:chats)))))
  (pi-test/chat:idle (chat-on "shown-session"))
  (pi-test/chat:idle (chat-on "left-session"))
  (test-user:settle)
  (let ([v (layout:selected-view)])
    (check (holds? v (chat-on "shown-session")))
    (check-equal? "end" (kept v))
    (views:previous-buffer! v)
    (test-user:settle)
    (check (holds? v (chat-on "left-session")))
    (check-equal? "end" (kept v))))
