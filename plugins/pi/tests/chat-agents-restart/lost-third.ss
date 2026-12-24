#!tuna
(import (tuna) (test) (test-user) (test-runner) (agents) (pi client) (pi-test chat) (pi-test turns) (pi-test kept))

(test "the start after that says the same and tells nothing, until the chat works again"
  (for-each pi-test/chat:idle (pi/client:chats))
  (test-runner:wait-for-value '("ended" "lost" "resting") (lambda () (map car (pi-test/kept:states))))
  (test-user:settle)
  (check-equal? '(finished failed idle) (map cadr (pi-test/kept:states)))
  (check-equal? '() (getprop 'pi-test 'told '()))
  (let* ([lost (pi-test/kept:chat-on "lost")] [f (pi-test/chat:fake lost)])
    (check (pi/client:chat-interrupted-at lost))
    (pi-test/turns:turn! f "a1" (pi-test/kept:done))
    (pi-test/turns:wait-for-state '(finished "Finished: Done") lost)
    (check-equal? #f (pi/client:chat-interrupted-at lost))))

(for-each pi/client:stop! (pi/client:chats))
