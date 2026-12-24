#!tuna
(import (tuna) (test) (test-user) (test-runner) (keys) (options) (tables) (buffers) (views) (layout) (files) (chat) (acp client) (acp)
        (acp-test) (acp-test fake) (chat-test) (chat-test picking) (acp-test chat))

(keys:bind! keys:global "C-c a s" acp:start)

(define home (getenv "HOME"))

(call-with-output-file (string-append home "/notes.txt") (lambda (p) (put-string p "one\n")))

(acp-test/chat:define-agent! 'other "Other")

(layout:switch-to-buffer (files:visit (string-append home "/notes.txt")))

(test "acp:start reads an agent by title, acp:agent's first, each with its command, and shows a new chat with it in the selected view"
  (test-user:press! "C-c a s")
  (check-equal? '("Fake" "Claude" "Other") (chat-test/picking:texts))
  (check-equal? (cons 'shadow "claude-agent-acp") (cadr (assoc "Claude" (chat-test/picking:rows))))
  (check-equal? (cons 'shadow (apply string-append (car (acp-test/fake:command)) (map (lambda (part) (string-append " " part)) (cdr (acp-test/fake:command)))))
    (cadr (assoc "Other" (chat-test/picking:rows))))
  (test-user:type! "Oth")
  (chat-test/picking:settled)
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (pair? (acp/client:sessions))))
  (let ([s (car (acp/client:sessions))])
    (check-equal? (list 'other (string-append home "/")) (list (acp/client:session-agent s) (acp/client:session-directory s)))
    (check (eq? s (chat-test:current)))
    (acp-test:idle s)))

(test "a second start makes another chat, though one with the agent is open in the folder"
  (layout:switch-to-buffer (files:visit (string-append home "/notes.txt")))
  (test-user:press! "C-c a s")
  (chat-test/picking:settled)
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (= 2 (length (acp/client:sessions)))))
  (check-equal? '(other fake) (map acp/client:session-agent (acp/client:sessions)))
  (check (eq? (cadr (acp/client:sessions)) (chat-test:current))))

(test "C-g reads no agent and starts nothing"
  (test-user:press! "C-c a s")
  (chat-test/picking:settled)
  (test-user:press! "C-g")
  (check-equal? 2 (length (acp/client:sessions))))

(test "acp:start checks what code passes it"
  (check-equal? "not an agent of acp/client:agents" (chat-test:raised (lambda () (acp:start 'nobody)))))
