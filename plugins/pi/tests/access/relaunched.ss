#!tuna
(import (tuna) (test) (test-runner) (processes) (pi client) (test-pi) (pi-test))

(test "the chat is started again read-only"
  (test-runner:wait-until (lambda () (pair? (pi/client:chats))))
  (let ([chat (car (pi/client:chats))])
    (pi-test:idle chat)
    (check (not (= (call-with-input-file "pi-pid" read) (processes:pid (pi/client:chat-process chat)))))
    (check-equal? (pi/client:access read-only) (pi/client:chat-access chat))
    (check-equal? '("--tools" "read,grep,find,ls" "--no-mcp")
                  (list-tail (test-pi:arguments (pi-test:fake chat)) (- (length (test-pi:arguments (pi-test:fake chat))) 3)))
    (pi/client:restart! chat)
    (check (member "--no-mcp" (test-pi:arguments (pi-test:fake chat))))
    (pi/client:stop! chat)))
