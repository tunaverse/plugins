#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (tables) (commands) (keys) (buffers) (document) (views) (layout)
        (layout-split) (modes) (files) (kill-ring) (status-line) (chat) (chat conversation) (chat source) (chat-test fake-talks) (chat-test fake-agents) (transient-test) (chat-test))

(define home (getenv "HOME"))

(define (syntax-error? message)
  (lambda (c) (and (syntax-violation? c) (string=? message (condition-message c)))))

(test "a source names every clause of each group it gives; a clause or a group that is missing, given twice or unknown is a syntax error"
  (for-each
    (lambda (module message) (check-raises (syntax-error? message) (load-module! (list 'chat-test 'bad-source module))))
    '(no-conversation title-twice no-prompt half-questions unknown-group unknown-clause)
    '("the mode clause of session is required" "clause given twice" "the prompt group is required" "the id clause of questions is required"
      "unknown group" "unknown clause")))

(test "a value no loaded source accepts is not a chat"
  (check-equal? "not a chat" (chat-test:raised (lambda () (chat/conversation:buffer 'x))))
  (check-equal? "not a chat" (chat-test:raised (lambda () (chat/conversation:show! "talk")))))

(define e (chat-test/fake-talks:start 'echo home))

(define p (chat-test/fake-talks:start 'parrot home))

(test "each source's chats share chat's buffer, keys and segments; RET sends the prompt into the source's history"
  (chat/conversation:show! e)
  (check-equal? (string-append "*echo: " (path-last home) "*") (buffers:name (views:buffer (chat-test:view))))
  (check (eq? e (chat-test:current)))
  (check-equal? 'chat-test/fake-agents:mode (modes:major-mode (views:buffer (chat-test:view))))
  (test-user:type! "hello")
  (test-user:press! "RET")
  (check-equal? '((send . "hello")) (chat-test/fake-talks:talk-sent e))
  (check-equal? '("hello") (chat-test/fake-agents:echo-history))
  (check-equal? "\n" (chat-test:shown e)))

(test "C-RET takes the text into a running turn when the source can; with no turn running it sends as RET does"
  (chat-test/fake-talks:working! e #t)
  (test-user:type! "now")
  (test-user:press! "C-RET")
  (chat-test/fake-talks:working! e #f)
  (test-user:type! "idle")
  (test-user:press! "C-RET")
  (check-equal? '((send . "idle") (send-now . "now") (send . "hello")) (chat-test/fake-talks:talk-sent e)))

(test "a source without send-now refuses C-RET while its agent works, and the text stays; idle, C-RET sends"
  (chat/conversation:show! p)
  (chat-test/fake-talks:working! p #t)
  (test-user:type! "wait")
  (check-equal? '("Parrot takes no text into a running turn") (chat-test:press! "C-RET"))
  (check-equal? "wait\n" (chat-test:shown p))
  (chat-test/fake-talks:working! p #f)
  (test-user:press! "C-RET")
  (check-equal? '((send . "wait")) (chat-test/fake-talks:talk-sent p))
  (check-equal? '("wait") (chat-test/fake-agents:parrot-history))
  (check-equal? '("idle" "now" "hello") (chat-test/fake-agents:echo-history)))

(test "without a follow-up clause M-RET sends as RET does"
  (test-user:type! "later")
  (test-user:press! "M-RET")
  (check-equal? '((send . "later") (send . "wait")) (chat-test/fake-talks:talk-sent p)))

(test "the status segment joins the source's status fields, else shows its activity, and counts what is queued"
  (check-equal? "Parrot · idle" (chat:show-status (chat-test:view)))
  (chat-test/fake-talks:queue! p '("a") '("b"))
  (check-equal? "Parrot · idle · 2 queued" (chat:show-status (chat-test:view)))
  (chat-test/fake-talks:queue! p '() '())
  (chat/conversation:show! e)
  (check-equal? "idle" (chat:show-status (chat-test:view)))
  (chat-test/fake-talks:queue! e '() '("c"))
  (check-equal? "idle · 1 queued" (chat:show-status (chat-test:view)))
  (chat-test/fake-talks:queue! e '() '()))

(define (settling choice) (lambda () (chat-test/fake-agents:settle! e choice)))

(test "a conversation in trouble ends with a notice holding a button for what to do about it, which C-c C-x does too"
  (chat-test/fake-talks:exited! e #t)
  (test-user:settle)
  (let ([notices (test-user:elements (test-user:screen) "chat-notice")])
    (check-equal? "Restart Echo" (test-user:element-text (car (reverse notices)))))
  (test-user:click-element! (car (test-user:elements (test-user:screen) "ui-button")))
  (test-user:settle)
  (check-equal? '(1 #f ()) (list (chat-test/fake-talks:talk-restarts e) (chat-test/fake-talks:talk-exited? e)
                                 (test-user:elements (test-user:screen) "ui-button")))
  (check-equal? '("Echo has nothing to try again") (chat-test:press! "C-c C-x"))
  (chat-test/fake-talks:exited! e (chat/source:trouble "It is an old one." "Try again" (settling 'again)))
  (test-user:settle)
  (check-equal? "It is an old one. Try again"
    (test-user:element-text (car (reverse (test-user:elements (test-user:screen) "chat-notice")))))
  (test-user:click-element! (car (test-user:elements (test-user:screen) "ui-button")))
  (chat-test/fake-talks:exited! e (chat/source:trouble "Connecting…" "Now" (settling 'now) (chat/source:level info)))
  (test-user:press! "C-c C-x")
  (check-equal? '((trouble . now) (trouble . again) (trouble . restart)) (chat-test/fake-talks:talk-answered e))
  (chat-test/fake-talks:talk-answered-set! e '())
  (chat/conversation:show! p)
  (check-equal? '("Parrot has nothing to try again") (chat-test:press! "C-c C-x"))
  (chat/conversation:show! e))

(test "agents:next goes to the chat that has waited longest, whatever its source; on its answers a key answers with the answer that has it"
  (chat-test/fake-talks:ask! p "p1" "Proceed?" '(((label . "Go") (key . #f) (value . go))))
  (test-user:settle)
  (chat-test/fake-talks:ask! e "e1" "Allow?" '(((label . "Yes") (key . "y") (value . yes)) ((label . "No") (key . "n") (value . no))))
  (test-user:settle)
  (test-user:press! "C-x a TAB")
  (check (eq? p (chat-test:current)))
  (check-equal? '("no answer on y") (chat-test:press! "y"))
  (test-user:press! "RET")
  (check-equal? '(("p1" . go)) (chat-test/fake-talks:talk-answered p))
  (test-user:press! "C-x a TAB")
  (check (eq? e (chat-test:current)))
  (check-equal? '("no answer on x") (chat-test:press! "x"))
  (test-user:press! "n")
  (check-equal? '(("e1" . no)) (chat-test/fake-talks:talk-answered e))
  (check-equal? '("No agent needs you") (chat-test:press! "C-x a")))

(test "without a fork clause f raises; without last-reply the last reply drawn is copied, as its item text"
  (chat/conversation:show! p)
  (check-equal? '("Parrot cannot fork") (chat-test:reports-during (lambda () (chat-test:run! chat:fork))))
  (chat/conversation:show! e)
  (check-equal? '("Echo has not replied yet") (chat-test:reports-during (lambda () (chat-test:run! chat:copy-last-reply))))
  (chat-test/fake-talks:reply! e "Done *now*")
  (test-user:settle)
  (chat-test:run! chat:copy-last-reply)
  (check-equal? "Done *now*" (kill-ring:text (kill-ring:current))))

(test "without item-text either there is nothing to copy, though the agent has replied"
  (chat-test/fake-talks:reply! p "Polly")
  (chat/conversation:show! p)
  (test-user:settle)
  (check-equal? '("nothing to copy") (chat-test:reports-during (lambda () (chat-test:run! chat:copy-last-reply)))))

(define (status-of window)
  (find (lambda (el) (equal? (test-user:element-text el) (chat:show-status window)))
        (test-user:elements (test-user:screen) "status-line-segment")))

(test "a click on a chat's status segment selects its window and shows its chat's menu there"
  (let* ([parrot-window (chat-test:view)] [echo-window (layout-split:split-view! parrot-window (layout-split:direction row))])
    (views:set-buffer! echo-window (chat/conversation:buffer e))
    (test-user:settle)
    (check (eq? parrot-window (chat-test:view)))
    (test-user:click-element! (status-of echo-window))
    (check-equal? (string-append "Echo in ~") (car (transient-test:menu)))
    (check (eq? echo-window (chat-test:view)))
    (test-user:press! "C-g")
    (layout:select! parrot-window)))

(test "chat/source:conversation? accepts a loaded source's conversation, and chat/conversation:chats-for gives every live one for no buffer"
  (check-equal? '(#t #t #f 2) (list (chat/source:conversation? e) (chat/source:conversation? p) (chat/source:conversation? 'x) (length (chat/conversation:chats-for #f)))))

(test "with no chat in the buffer's project, chat:toggle starts one of chat:default-source"
  (options:set! chat:default-source 'chat-test/fake-agents:parrot)
  (mkdir (string-append home "/other"))
  (call-with-output-file (string-append home "/other/notes.txt") (lambda (port) (put-string port "a\n")))
  (layout:switch-to-buffer (files:visit (string-append home "/other/notes.txt")))
  (test-user:press! "C-c a t")
  (let ([started (chat-test:current)])
    (check-equal? '(parrot #f) (list (chat-test/fake-talks:talk-kind started) (eq? started p)))
    (check-equal? (string-append home "/other/") (chat-test/fake-talks:talk-directory started)))
  (check-equal? '(3 1) (list (length (chat/conversation:chats-for (chat/conversation:buffer e))) (length (chat/conversation:chats-for (chat/conversation:buffer e) 'chat-test/fake-agents:echo))))
  (options:unset! chat:default-source))

