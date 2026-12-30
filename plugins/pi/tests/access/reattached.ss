#!tuna
(import (tuna) (test) (test-runner) (processes) (pi client) (test-pi) (pi-test))

(test "the chat has its Pi back, read-only"
  (test-runner:wait-until (lambda () (pair? (pi/client:chats))))
  (let ([chat (car (pi/client:chats))])
    (test-runner:wait-until (lambda () (pi/client:chat-process chat)))
    (check-equal? (call-with-input-file "pi-pid" read) (processes:pid (pi/client:chat-process chat)))
    (check-equal? (pi/client:access read-only) (pi/client:chat-access chat))
    (check (member "--no-mcp" (test-pi:arguments (pi-test:fake chat))))
    (pi/client:stop! chat)))
