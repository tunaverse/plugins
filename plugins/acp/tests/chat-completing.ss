#!tuna
(import (tuna) (test) (test-user) (test-runner) (chat) (chat conversation) (acp client) (acp) (acp-test) (chat-test)
        (chat-test picking) (acp-test chat))

(define project (string-append (getenv "HOME") "/src/tuna"))

(system (string-append "mkdir -p " project "/lib && git init -q " project))

(call-with-output-file (string-append project "/lib/a.txt") (lambda (p) (put-string p "one\n")))

(define s (acp-test/chat:shown (string-append project "/")))

(test "TAB completes @ and a path from the files of the chat folder's project"
  (test-user:type! "see @l")
  (test-user:press! "TAB")
  (check-equal? '("lib/" "lib/a.txt") (chat-test/picking:texts))
  (test-user:press! "C-g")
  (chat/conversation:set-prompt! s ""))

(test "TAB completes / at the prompt's start from the agent's commands, with their descriptions; a sole one is put in"
  (acp-test/chat:to-prompt! s)
  (test-user:type! "/")
  (test-user:press! "TAB")
  (check (member '("/review" (shadow . "Review the changes")) (chat-test/picking:rows)))
  (test-user:press! "C-g")
  (chat/conversation:set-prompt! s "")
  (test-user:type! "/rev")
  (test-user:press! "TAB")
  (test-runner:wait-until (lambda () (not (chat-test/picking:session))))
  (check-equal? "/review" (chat-test:prompt-text s)))
