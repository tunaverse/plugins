#!tuna
(import (tuna) (test) (pi client) (pi-test reopening))

(test "this Tuna ends before its chat has its Pi back"
  (check-equal? '(#f) (map pi/client:chat-process (pi/client:chats))))
