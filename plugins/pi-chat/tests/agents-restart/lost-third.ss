(import (tuna) (test) (test-user) (test-runner) (agents) (pi) (pi-chat-test) (pi-chat-test turns) (pi-chat-test kept))

(test "the start after that says the same and tells nothing, until the chat works again"
  (for-each pi-chat-test:idle (pi:chats))
  (test-runner:wait-for-value '("ended" "lost" "resting") (lambda () (map car (pi-chat-test/kept:states))))
  (test-user:settle)
  (check-equal? '(finished failed idle) (map cadr (pi-chat-test/kept:states)))
  (check-equal? '() (getprop 'pi-chat-test 'told '()))
  (let* ([lost (pi-chat-test/kept:chat-on "lost")] [f (pi-chat-test:fake lost)])
    (check (pi:chat-interrupted-at lost))
    (pi-chat-test/turns:turn! f "a1" (pi-chat-test/kept:done))
    (pi-chat-test/turns:wait-for-state '(finished "Finished: Done") lost)
    (check-equal? #f (pi:chat-interrupted-at lost))))

(for-each pi:stop! (pi:chats))
