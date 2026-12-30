#!tuna
(import (tuna) (test) (pi client))

(test "no chat comes back"
  (check-equal? '() (pi/client:chats)))
