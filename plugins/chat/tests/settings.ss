#!tuna
(import (tuna) (test) (test-user) (test-runner) (tables) (commands) (chat) (chat source) (chat conversation) (chat-test) (chat-test picking)
        (chat-test fake-talks) (chat-test fake-agents) (chat-test fake-workers))

(define home (getenv "HOME"))

(define t (chat-test/fake-talks:start 'worker home))

(define e (chat-test/fake-talks:start 'echo home))

(define (now id) (chat/source:setting-now (chat/source:setting-of (chat/source:entry-of t) t id)))

(chat/conversation:show! t)

(test "C-c C-m reads the model, and what it was set to is said"
  (test-user:press! "C-c C-m")
  (check-equal? "Model: " (substring (chat-test:asking) 0 7))
  (check-equal? '("Model: vendor/large") (chat-test:reports-during (lambda () (chat-test/picking:pick! "vendor/l"))))
  (check-equal? "large" (now 'model)))

(test "C-c C-s reads a setting, each with the choice in use, and then its choice"
  (test-user:press! "C-c C-s")
  (check-equal? '(("Model" (shadow . "large")) ("Mode" (shadow . "ask")) ("Read together" (shadow . "off"))) (chat-test/picking:rows))
  (chat-test/picking:pick! "Read")
  (check-equal? '("on" "off") (list-sort string>? (chat-test/picking:texts)))
  (chat-test/picking:pick! "on")
  (check-equal? "on" (now 'together)))

(test "C-c C-a steps through the modes, after the last the first"
  (check-equal? '("Mode: allow") (chat-test:press! "C-c C-a"))
  (check-equal? '("Mode: ask") (chat-test:press! "C-c C-a"))
  (check-equal? "ask" (now 'mode)))

(test "a setting's slash name takes the choice it names at once; other text starts the read with it, and none reads"
  (test-user:type! "/model vendor/small")
  (check-equal? '("Model: vendor/small") (chat-test:press! "RET"))
  (check-equal? #f (chat-test/picking:session))
  (test-user:type! "/model vendor/l")
  (test-user:press! "RET")
  (chat-test/picking:settled)
  (check-equal? '("vendor/l" ("vendor/large")) (list (chat-test/picking:input) (chat-test/picking:texts)))
  (test-user:press! "C-g")
  (test-user:type! "/model")
  (test-user:press! "RET")
  (check-equal? 2 (length (chat-test/picking:texts)))
  (test-user:press! "C-g"))

(test "a chat whose source has no such setting says so"
  (chat/conversation:show! e)
  (check-equal? '("Echo offers no model") (chat-test:press! "C-c C-m"))
  (check-equal? '("Echo offers no mode") (chat-test:press! "C-c C-a"))
  (check-equal? '("Echo has no settings") (chat-test:press! "C-c C-s")))

(test "each command is marked for the modes of the sources that can do it, so M-x offers it in their chats alone"
  (define (marks command) (tables:ref commands:command-modes command #f))
  (check-equal? '(chat:mode) (marks chat:new-session))
  (check-equal? '(chat-test/fake-workers:mode) (marks chat:select-model))
  (check-equal? 2 (length (marks chat:fork)))
  (check-equal? #t (marks chat:resume)))
