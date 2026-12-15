(import (tuna) (test) (test-runner) (test-user) (test-browser) (browse-url))

(define page (test-browser:open))

;; A page may open a tab only while its user acts on it, and the call
;; runs as its screen arrives.
(test "a new tab the browser blocks is told to Tuna, which warns with the address"
  (let ([reported (test-runner:reports-during
                    (lambda ()
                      (browse-url:open "https://tuna.example/guide" (test-browser:client page))
                      (test-user:show! "opened|")
                      (test-browser:wait-for-applied page))
                    1)])
    (check (warning? (car reported)))
    (check-equal? '("The browser blocked the new tab for https://tuna.example/guide") (map condition-message reported))))
