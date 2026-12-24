#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (ask) (keys) (buffers) (layout) (files) (transient) (transient-test) (agents) (chat) (chat source)
        (chat conversation) (chat drawing) (chat menu) (chat-test) (chat-test picking) (chat-test fake-talks) (chat-test fake-agents) (chat-test fake-workers))

(define home (getenv "HOME"))

(define (group name) (assoc name (cdr (transient-test:menu))))

(layout:switch-to-buffer (buffers:make "notes" "one\n"))

(test "outside a chat C-c C-p is no key and the menu is refused"
  (check-equal? '("C-c C-p is undefined") (chat-test:press! "C-c C-p"))
  (check-equal? '("not in a chat") (chat-test:reports-during (lambda () (chat-test:run! chat:menu)))))

(define t (chat-test/fake-talks:start 'worker home))

(chat/conversation:show! t)

(test "C-c C-p shows what every chat has, the source's settings with the choice in use, and its actions under their group"
  (test-user:press! "C-c C-p")
  (check-equal?
    '("Worker in ~"
      ("Session" ("n" "New") ("r" "Resume") ("f" "Fork") ("C" "Clone") ("N" "Name") ("c" "Compact")
        ("Q" "Stop it and close the chat"))
      ("Settings" ("m" "Model (small)") ("M" "Mode (ask)") ("u" "Read together (off)"))
      ("Worker" ("w" "Wave"))
      ("More" ("/" "Command (3)") ("," "Any setting"))
      ("Display" ("T" "Finished thinking (folded)") ("o" "Fold or unfold every block") ("y" "Copy the last reply")))
    (transient-test:menu))
  (test-user:press! "C-g")
  (check-equal? #f (transient-test:menu)))

(test "a setting that steps takes its next choice and the menu stays, drawn anew; so does an action that stays"
  (test-user:press! "C-c C-p u")
  (test-runner:wait-until (lambda () (equal? '("u" "Read together (on)") (cadddr (group "Settings")))))
  (test-user:press! "u")
  (test-runner:wait-until (lambda () (equal? '("u" "Read together (off)") (cadddr (group "Settings")))))
  (chat-test/fake-workers:forget!)
  (test-user:press! "w")
  (check-equal? '((wave "all")) (chat-test/fake-workers:asked))
  (check (transient-test:menu))
  (test-user:press! "C-g"))

(test "any other setting closes the menu and reads its choice, the one in use first, which RET keeps"
  (test-user:press! "C-c C-p m")
  (check-equal? #f (transient-test:menu))
  (check-equal? '(("vendor/small" (shadow . "Quick")) ("vendor/large" (shadow . "Slow"))) (chat-test/picking:rows))
  (chat-test/picking:pick! "vendor/l")
  (test-user:press! "C-c C-p")
  (check-equal? '("m" "Model (large)") (cadr (group "Settings")))
  (test-user:press! "m")
  (check-equal? '("vendor/large" "vendor/small") (chat-test/picking:texts))
  (test-user:press! "RET")
  (test-user:press! "C-c C-p")
  (check-equal? '("m" "Model (large)") (cadr (group "Settings")))
  (test-user:press! "C-g"))

(test "the title is the session's name, and what an agent offers against its trouble is on R"
  (chat-test/fake-talks:name! t "Parser")
  (test-user:press! "C-c C-p")
  (check-equal? "Worker: Parser" (car (transient-test:menu)))
  (test-user:press! "C-g")
  (let ([e (chat-test/fake-talks:start 'echo home)])
    (chat/conversation:show! e)
    (test-user:press! "C-c C-p")
    (check-equal? '("Session" ("n" "New") ("f" "Fork") ("Q" "Stop it and close the chat")) (group "Session"))
    (check-equal? '(#f #f) (list (group "Settings") (group "Worker")))
    (chat-test/fake-talks:exited! e #t)
    (test-runner:wait-until (lambda () (member '("R" "Restart Echo") (group "Session"))))
    (test-user:press! "R")
    (test-user:settle)
    (check-equal? 1 (chat-test/fake-talks:talk-restarts e))
    (chat/conversation:show! t)))

(test "an entry of the source's on a key of the chat's own is left out, with a warning"
  (chat-test/fake-workers:wave-on! "T")
  (check-equal? '("the computed entry T is left out: the menu has its key")
    (chat-test:reports-during (lambda () (test-user:press! "C-c C-p") (test-user:settle))))
  (check-equal? #f (group "Worker"))
  (test-user:press! "C-g")
  (chat-test/fake-workers:wave-on! "w"))

(test "an entry added with transient:add! shows in every chat's menu"
  (transient:add! chat/menu:menu "Mine" (transient:command "z" "Fold all" chat:toggle-all-blocks))
  (test-user:press! "C-c C-p")
  (check-equal? '("Mine" ("z" "Fold all")) (group "Mine"))
  (test-user:press! "C-g"))
