(import (tuna) (test) (acp) (acp-test) (acp-test fake) (test-remote))

(acp-test:use-fake!)

(define there (test-remote:there (getenv "HOME")))

(test "a session in a folder on another computer is refused before there is one, and the next one here starts"
  (check-equal? (string-append "An agent, not yet on another computer: " there)
    (guard (c [#t (condition-message c)]) (acp:start 'fake there)))
  (check-equal? '() (acp:sessions))
  (let ([s (acp:start 'fake (getenv "HOME"))])
    (acp-test:idle s)
    (check-equal? (list s) (acp:sessions))))
