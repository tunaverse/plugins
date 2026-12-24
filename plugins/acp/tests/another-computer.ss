#!tuna
(import (tuna) (test) (acp client) (acp-test) (acp-test fake) (test-remote))

(acp-test:use-fake!)

(define there (test-remote:there (getenv "HOME")))

(test "the saved sessions of a folder on another computer are refused"
  (check-equal? (string-append "An agent, not yet on another computer: " there)
    (guard (c [#t (condition-message c)]) (acp/client:saved-sessions 'fake there))))

(test "a session in a folder on another computer is refused before there is one, and the next one here starts"
  (check-equal? (string-append "An agent, not yet on another computer: " there)
    (guard (c [#t (condition-message c)]) (acp/client:start 'fake there)))
  (check-equal? '() (acp/client:sessions))
  (let ([s (acp/client:start 'fake (getenv "HOME"))])
    (acp-test:idle s)
    (check-equal? (list s) (acp/client:sessions))))
