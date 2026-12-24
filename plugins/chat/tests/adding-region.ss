#!tuna
(import (tuna) (test) (test-user) (test-runner) (buffers) (views) (layout) (files) (keys) (agents) (agent-picker) (chat) (chat conversation)
        (chat-test) (chat-test picking) (chat-test fake-talks) (chat-test fake-agents))

(keys:bind! keys:global "C-c a o" chat:add-region-to)

(define home (getenv "HOME"))

(define project (string-append home "/src/tuna"))

(system (string-append "mkdir -p " project "/lib && git init -q " project))

(call-with-output-file (string-append project "/lib/a.txt") (lambda (p) (put-string p "one\ntwo\nthree\n")))

(define file-buffer (files:visit (string-append project "/lib/a.txt")))

(layout:switch-to-buffer file-buffer)

(define chat (chat-test/fake-talks:start 'echo (string-append project "/")))

(define other (chat-test/fake-talks:start 'echo home))

(test-user:settle)

(test "chat:add-region-to adds the region to a chosen chat's prompt, the region's project's chats first, each with its state, shows the chat and leaves the region inactive"
  (layout:switch-to-buffer file-buffer)
  (views:set-mark! (chat-test:view) #f)
  (check-equal? '("the region is empty") (chat-test:press! "C-c a o"))
  (views:set-point! (chat-test:view) 4)
  (views:set-mark! (chat-test:view) 13)
  (test-user:press! "C-c a o")
  (check-equal? (list '("*echo: tuna*" (shadow . "Idle")) (list (string-append "*echo: " (path-last home) "*") '(shadow . "Idle"))) (chat-test/picking:rows))
  (test-user:press! "RET")
  (check-equal? "*echo: tuna*" (buffers:name (views:buffer (chat-test:view))))
  (check-equal? "lib/a.txt:1-3" (chat-test:prompt-text chat))
  (layout:switch-to-buffer file-buffer)
  (check-equal? #f (views:mark (chat-test:view)))
  (chat/conversation:set-prompt! chat ""))

(test "called with what is no chat, it raises not a chat"
  (check-equal? "not a chat" (chat-test:raised (lambda () (chat:add-region-to 'chat)))))

(test "with no chat open there is nothing to choose"
  (for-each chat-test/fake-talks:end! (list chat other))
  (test-user:settle)
  (layout:switch-to-buffer file-buffer)
  (views:set-mark! (chat-test:view) 4)
  (check-equal? '("no chat is open") (chat-test:press! "C-c a o")))
