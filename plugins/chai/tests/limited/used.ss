#!tuna
(import (tuna) (test) (test-runner) (chai-test) (chai client) (chai) (chat conversation))

(chai-test:serve!)

(test "a session held to reading is still so when Chai gets it only after a restart of Tuna"
  (test-runner:wait-until (lambda () (pair? (chai/client:chats))))
  (let ([s (car (chai/client:chats))])
    (chat/conversation:show! s)
    (chai-test:waiting-for chai/client:connected?)
    (chai-test:ask-and-wait! s (chai-test:script "tried" (list (chai-test:tool "write" "path" "made.txt" "content" "x"))))
    (check (chai-test:contains? (chai-test:shown s) "tried"))
    (check (not (file-exists? (string-append (chai-test:work) "/made.txt"))))))
