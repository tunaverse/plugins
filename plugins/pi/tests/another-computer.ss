#!tuna
(import (tuna) (test) (pi client) (test-pi) (pi-test) (processes) (test-remote))

(define there (test-remote:there (getenv "HOME")))

(test "the sessions of a folder on another computer are refused"
  (check-equal? (string-append "Pi, not yet on another computer: " there)
    (guard (c [#t (condition-message c)]) (pi/client:sessions there))))

(test "a chat in a folder on another computer is refused before there is one, and no Pi runs"
  (check-equal? (string-append "Pi, not yet on another computer: " there)
    (guard (c [#t (condition-message c)]) (pi/client:start there)))
  (check-equal? '(() ()) (list (pi/client:chats) (filter processes:held? (processes:all)))))
