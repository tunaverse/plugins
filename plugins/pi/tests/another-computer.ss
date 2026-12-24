(import (tuna) (test) (pi) (test-pi) (pi-test) (processes) (test-remote))

(define there (test-remote:there (getenv "HOME")))

(test "a chat in a folder on another computer is refused before there is one, and no Pi runs"
  (check-equal? (string-append "Pi, not yet on another computer: " there)
    (guard (c [#t (condition-message c)]) (pi:start there)))
  (check-equal? '(() ()) (list (pi:chats) (filter processes:held? (processes:all)))))
