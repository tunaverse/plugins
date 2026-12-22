(import (tuna) (test) (pi) (pi-test reopening))

(test "this Tuna ends before its chat has its Pi back"
  (check-equal? '(#f) (map pi:chat-process (pi:chats))))
