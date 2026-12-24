#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (views) (layout) (buffers) (document) (saved) (commands) (tables) (agents)
        (chat) (chat branches) (chat conversation) (chat looking) (chat source) (chat-test fake-trees) (chat-test fake-workers) (chat-test))

(define home (getenv "HOME"))

(define done (agents:outcome finished))

(define t (chat-test/fake-trees:start home))

(chat-test/fake-trees:grow! t
  '("m1" #f message "Fix the login")
  `("r1" "m1" reply "Fixed" ,done)
  '("m2" "r1" message "Make it last a day")
  `("r2" "m2" reply "It lasts" ,done)
  '("m3" "r1" message "Use a token")
  `("r3" "m3" reply "It renews" ,done))

(chat/conversation:show! t)

(test-user:settle)

(define b (chat/conversation:buffer t))

(define (at! text)
  (chat-test:at! b text))

(define (texts class) (map test-user:element-text (test-user:elements (test-user:screen) class)))

(define (said) (texts "chat-user-message"))

(define (line) (texts "chat-place"))

(define (prompt) (chat-test:prompt-text t))

(define (press! . keys)
  (let ([reports (apply append (map (lambda (k) (let ([told (chat-test:press! k)]) (test-user:settle) told)) keys))])
    reports))

;; A question comes once the agent has told its tree.
(define (answer! question key)
  (test-runner:wait-until
    (lambda ()
      (let ([asking (chat-test:asking)] [n (string-length question)])
        (and asking (>= (string-length asking) n) (string=? question (substring asking 0 n)))))
    chat-test:asking)
  (press! key))

(define (type! text) (test-user:type! text) (test-user:settle))

(define (log) (chat-test/fake-trees:log! t))

(test "a message said in several ways shows which it is, and one said once shows nothing"
  (check-equal? '("Fix the login" "Use a token‹ 2 of 2 ›") (said)))

(test "[ shows the version before with what followed it, point on it, and tells the agent nothing"
  (at! "Use a token")
  (press! "[")
  (check-equal? '("Fix the login" "Make it last a day‹ 1 of 2 ›") (said))
  (check-equal? '("Another branch Go on from here Back") (line))
  (check-equal? "Fix the login\nFixed\n" (document:text (buffers:document b) 0 (views:point (chat-test:view))))
  (check-equal? '("no earlier version") (press! "["))
  (check-equal? '() (log)))

(test "] comes back to the branch the agent is on, where nothing stands above the prompt"
  (press! "]")
  (check-equal? '(("Fix the login" "Use a token‹ 2 of 2 ›") ()) (list (said) (line)))
  (check-equal? '("no later version") (press! "]")))

(test "a click on an arrow does the same"
  (test-user:click-element! (car (test-user:elements (test-user:screen) "chat-turn")))
  (test-user:settle)
  (check-equal? '("Fix the login" "Make it last a day‹ 1 of 2 ›") (said))
  (press! "C-c C-b")
  (check-equal? '() (line)))

(test "e puts the message in the prompt and ends the chat before it; Back gives the draft again"
  (press! "M->")
  (type! "a draft")
  (at! "It renews")
  (press! "e")
  (check-equal? '("Use a token" ("Fix the login") ("Editing what you said Back")) (list (prompt) (said) (line)))
  (check-equal? (chat/conversation:prompt-end t) (views:point (chat-test:view)))
  (press! "C-c C-b")
  (check-equal? '("a draft" ("Fix the login" "Use a token‹ 2 of 2 ›") ()) (list (prompt) (said) (line)))
  (check-equal? '() (log)))

(test "what was changed in an edit that is given up is in the prompt's history"
  (at! "Use a token")
  (press! "e")
  (type! " that renews")
  (check-equal? '("What you changed is in the prompt's history, on M-p") (press! "C-c C-b"))
  (check-equal? '("a draft" "Use a token that renews") (list (prompt) (car (chat-test/fake-trees:history)))))

(test "leaving finished work asks for a summary; a quit there leaves everything as it was"
  (at! "Use a token")
  (press! "e")
  (type! " that renews")
  (press! "RET")
  (test-runner:wait-until chat-test:asking)
  (check-equal? "Summarise the branch you leave? [n]o summary, [s]ummarise, [i]nstructions first, or [N]ever ask (RET for n) " (chat-test:asking))
  (press! "C-g")
  (check-equal? '("Use a token that renews" ("Editing what you said Back") ()) (list (prompt) (line) (log))))

(test "RET there takes no summary: the message is sent from its place and the draft comes back"
  (press! "RET")
  (answer! "Summarise" "RET")
  (test-runner:wait-until (lambda () (equal? "a draft" (prompt))))
  (check-equal? '((move "m3" #f) (send "Use a token that renews")) (log))
  (check-equal? '(("Fix the login" "Use a token that renews‹ 3 of 3 ›") ()) (list (said) (line)))
  (chat-test/fake-trees:grow! t `("r4" "n6" reply "Renewed" ,(agents:outcome cancelled))))

(test "a branch with no finished work is left without a question"
  (test-user:settle)
  (at! "Use a token that")
  (press! "e" "RET")
  (test-runner:wait-until (lambda () (equal? "a draft" (prompt))))
  (check-equal? '((move "n6" #f) (send "Use a token that renews")) (log))
  (chat-test/fake-trees:grow! t `("r5" "n8" reply "Again" ,done)))

(test "a summary with instructions holds the message; a cancel gives it back and nothing moved"
  (test-user:settle)
  (at! "Fix the login")
  (press! "e" "RET")
  (answer! "Summarise" "i")
  (type! "Mind the tests")
  (press! "RET")
  (test-runner:wait-until (lambda () (equal? '("Summarising what you leave…") (line))))
  (check-equal? "" (prompt))
  (check-equal? '("a message is on its way; C-c C-k stops it") (begin (type! "more") (press! "RET")))
  (press! "C-c C-k")
  (test-runner:wait-until (lambda () (equal? "Fix the login\nmore" (prompt))))
  (check-equal? '((move "m1" "Mind the tests") (cancel)) (log))
  (check-equal? '("Editing what you said Back") (line))
  (check-equal? '() (texts "chat-notice"))
  (press! "C-c C-b")
  (check-equal? '() (texts "chat-notice")))

(test "a summary that is made comes before the message"
  (at! "Fix the login")
  (press! "e" "RET")
  (answer! "Summarise" "s")
  (test-runner:wait-until (lambda () (chat-test/fake-trees:talk-waiting t)))
  (chat-test/fake-trees:summarised! t #t)
  (test-runner:wait-until (lambda () (equal? "a draft" (prompt))))
  (check-equal? '((move "m1" #t) (send "Fix the login")) (log))
  (check-equal? '("[branch summary]") (texts "chat-reply"))
  (check-equal? '("Fix the login‹ 2 of 2 ›") (said))
  (chat-test/fake-trees:grow! t `("r6" "n11" reply "Fixed anew" ,done))
  (test-user:settle))

(test "what came meanwhile holds the message, and the next RET sends it all the same"
  (at! "Fix the login")
  (press! "[")
  (press! "M->")
  (press! "C-a" "C-k")
  (type! "from here")
  (chat-test/fake-trees:grow! t '("x1" "r6" message "from elsewhere"))
  (press! "RET")
  (test-runner:wait-until (lambda () (pair? (texts "chat-notice"))))
  (check-equal? "from here" (prompt))
  (check-equal? '("Nothing was sent. Grower has gone on where it is since you came here. Do it again to go on from here all the same, or Back shows what is new.")
    (texts "chat-notice"))
  (check-equal? '() (log))
  (press! "RET")
  (answer! "Summarise" "n")
  (test-runner:wait-until (lambda () (equal? "" (prompt))))
  (check-equal? '((move "r5" #f) (send "from here")) (log))
  (check-equal? '() (texts "chat-notice")))

(test "a message meant for a branch waits for a yes while the agent works on another, and a no keeps it"
  (chat-test/fake-trees:grow! t `("r7" "n14" reply "There" ,(agents:outcome cancelled)))
  (test-user:settle)
  (at! "from here")
  (press! "e")
  (chat-test/fake-trees:work! t #t)
  (test-user:settle)
  (check-equal? '("Editing what you said · Grower is working on the branch it is on Back") (line))
  (press! "RET")
  (test-runner:wait-until chat-test:asking)
  (check-equal? "Grower is working where it is; stop it and go on from here? (y or n) " (chat-test:asking))
  (press! "n")
  (check-equal? '("from here" ()) (list (prompt) (log)))
  (press! "RET")
  (answer! "Grower" "y")
  (test-runner:wait-until (lambda () (equal? "" (prompt))))
  (check-equal? '((cancel) (move "n14" #f) (send "from here")) (log)))

(test "a refusal gives the message back, the place kept"
  (test-user:settle)
  (at! "from here")
  (press! "e")
  (chat-test/fake-trees:refuse-next! t "no key")
  (press! "RET")
  (test-runner:wait-until (lambda () (pair? (texts "chat-notice"))))
  (check-equal? "from here" (prompt))
  (check-equal? '(("Nothing was sent. Grower refused: no key") ("Editing what you said Back")) (list (texts "chat-notice") (line)))
  (press! "C-c C-b"))

(test "go on: at a reply the agent goes there, on a branch shown to its end, and where it is nothing moves"
  (chat-test/fake-trees:grow! t '("p1" "r7" message "two") `("p2" "p1" reply "both" ,done))
  (test-user:settle)
  (log)
  (at! "both")
  (check-equal? '("You are here") (press! "g"))
  (at! "There")
  (press! "g")
  (answer! "Summarise" "n")
  (test-runner:wait-until (lambda () (equal? '((move "r7" #f)) (chat-test/fake-trees:talk-log t))))
  (test-user:settle)
  (check-equal? '() (line))
  (check-equal? "There" (car (reverse (texts "chat-reply")))))

(test "never asking is chosen in the question and in the menu, over the option"
  (log)
  (options:set! chat/branches:summary (chat/branches:summary-choice always-ask))
  (check-equal? "Summary of a branch left (always asked)" (chat/branches:summary-text))
  (at! "Fix the login")
  (press! "e" "RET")
  (answer! "Summarise" "N")
  (test-runner:wait-until (lambda () (equal? "" (prompt))))
  (check-equal? #f (caddr (car (log))))
  (check-equal? "Summary of a branch left (never)" (chat/branches:summary-text))
  (commands:run chat/branches:step-summary)
  (check-equal? "Summary of a branch left (always made)" (chat/branches:summary-text)))

(test "C-c C-l labels what is at point, shown there, and an empty one removes it"
  (test-user:settle)
  (at! "Fix the login")
  (press! "C-c C-l")
  (type! "start")
  (press! "RET")
  (test-runner:wait-until (lambda () (equal? '("start") (texts "chat-label"))))
  (press! "C-c C-l")
  (answer! "Label (empty for none): start" "C-a")
  (press! "C-k" "RET")
  (test-runner:wait-until (lambda () (null? (texts "chat-label")))))

(test "a source without a tree has none of it"
  (check (memq 'chat-test/fake-trees:mode (tables:ref commands:command-modes chat/branches:edit '())))
  (check (not (memq 'chat-test/fake-workers:mode (tables:ref commands:command-modes chat/branches:edit '())))))
