#!tuna
(import (tuna) (test) (test-user) (test-runner) (views) (layout) (pi client) (chat) (pi) (pi-test chat) (pi-test long) (pi-test place) (views-test page))

(pi-test/long:save! "long-session" "Long")

(test "the window shows the lines it showed, the draft in its prompt"
  (test-runner:wait-until (lambda () (pair? (pi/client:chats))))
  (let ([chat (car (pi/client:chats))] [v (layout:selected-view)])
    (test-user:settle)
    (test-runner:wait-until (lambda () (and (views:buffer v) (pair? (pi-test/chat:texts "chat-reply")))))
    (test-user:settle)
    (let ([left (call-with-input-file "left" read)])
      (check-equal? left (pi-test/place:top v))
      (check-equal? (list 'new 'position (car left)) (views-test/page:placement (views-test/page:open 200) v)))
    (check-equal? "unsent words" (pi-test/chat:prompt-text chat))))
