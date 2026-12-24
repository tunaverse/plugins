#!tuna
(import (tuna) (test) (test-user) (test-runner) (hooks) (options) (ask) (buffers) (views) (chat) (chat conversation) (chat-test) (chat-test picking)
        (chat-test fake-talks) (chat-test fake-agents) (chat-test fake-workers))

(define home (getenv "HOME"))

(define questions '())

(define answer #f)

(options:set! ask:y-or-n-reader (lambda (question) (set! questions (cons question questions)) answer))

(define (asked-to thunk) (set! questions '()) (thunk) (test-user:settle) questions)

(test "C-c C-n goes on in a new session in the same buffer, the prompt kept; while an agent that ends with its chat works, or only its subagents do, it asks first"
  (let* ([p (chat-test/fake-talks:start 'parrot home)] [b (chat/conversation:buffer p)])
    (chat/conversation:show! p)
    (test-user:type! "draft")
    (chat-test/fake-talks:working! p #t)
    (check-equal? '("Parrot is working; stop it and start a new session? ") (asked-to (lambda () (test-user:press! "C-c C-n"))))
    (check (eq? p (chat-test:current)))
    (set! answer #t)
    (test-user:press! "C-c C-n")
    (test-user:settle)
    (let ([new (chat-test:current)])
      (check-equal? (list #f b "draft" home) (list (eq? new p) (chat/conversation:buffer new) (chat-test:prompt-text new) (chat-test/fake-talks:talk-directory new)))
      (check-equal? #f (memq p (chat/conversation:chats-for #f)))
      (check-equal? '() (asked-to (lambda () (test-user:press! "C-c C-n"))))
      (check-equal? #f (eq? new (chat-test:current)))
      (chat/conversation:set-prompt! (chat-test:current) ""))))

(define t (chat-test/fake-talks:start 'worker home))

(define (said! . texts) (for-each (lambda (text) (chat-test/fake-talks:add! t 'user text)) texts) (test-user:settle))

(chat/conversation:show! t)

(said! "First\nmessage" "Second" "Third")

(define (fork-list) (test-user:press! "C-c C-p f") (chat-test/picking:texts))

(test "f in the menu lists your messages by their first line, from the one at or before point back, then the later ones; the one chosen is in the copy's prompt"
  (check-equal? '("Third" "Second" "First") (fork-list))
  (test-user:press! "C-g")
  (chat-test:at! (chat/conversation:buffer t) "Second")
  (check-equal? '("Second" "First" "Third") (fork-list))
  (chat-test/fake-workers:forget!)
  (chat-test/picking:pick! "First")
  (check-equal? '(((fork 0)) "First\nmessage") (list (chat-test/fake-workers:asked) (chat-test:prompt-text (chat-test:current)))))

(test "a fork in the same chat asks while the agent works; n forks nothing, and y goes on in the copy"
  (let ([before (chat-test:current)] [e (chat-test/fake-talks:start 'echo home)])
    (chat-test/fake-talks:add! e 'user "Try it")
    (chat-test/fake-talks:working! e #t)
    (chat/conversation:show! e)
    (test-user:settle)
    (chat-test:at! (chat/conversation:buffer e) "Try it")
    (set! answer #f)
    (check-equal? '("Echo is working; stop it and fork? ") (asked-to (lambda () (test-user:press! "f"))))
    (check-equal? '() (chat-test/fake-talks:talk-sent e))
    (set! answer #t)
    (check-equal? 1 (length (asked-to (lambda () (test-user:press! "f")))))
    (check-equal? '((fork . 0)) (chat-test/fake-talks:talk-sent e))
    (check-equal? "Try it" (chat-test:prompt-text e))
    (chat/conversation:show! before)))

(test "/fork takes a message's first line at once, and an agent that forks into a chat of its own keeps this one; a clone goes on in this chat"
  (chat/conversation:set-prompt! (chat-test:current) "")
  (set! t (chat-test:current))
  (said! "Fourth")
  (chat-test/fake-workers:forget!)
  (test-user:type! "/fork Fourth")
  (test-user:press! "RET")
  (test-user:settle)
  (check-equal? '((fork 0)) (chat-test/fake-workers:asked))
  (let* ([f (chat-test:current)] [b (chat/conversation:buffer f)])
    (chat-test:run! chat:clone)
    (test-user:settle)
    (check-equal? '((clone) (fork 0)) (chat-test/fake-workers:asked))
    (check-equal? '(#f #t) (list (eq? f t) (and (memq t (chat/conversation:chats-for #f)) #t)))
    (check (eq? b (chat/conversation:buffer (chat-test:current))))))

(test "Q closes the chat, asking while the agent works; one that another plugin keeps is asked about at its next closing"
  (let* ([p (chat-test/fake-talks:start 'parrot home)] [b (chat/conversation:buffer p)] [keep (lambda (b) #f)])
    (define (stop!) (chat-test:run! chat:stop))
    (chat-test/fake-talks:working! p #t)
    (chat/conversation:show! p)
    (set! answer #f)
    (check-equal? '("Parrot is working; stop it and end the chat? ") (asked-to stop!))
    (check (buffers:live? b))
    (set! answer #t)
    (hooks:add! buffers:kill-queries keep -1)
    (check-equal? '("Parrot is working; stop it and end the chat? ") (asked-to stop!))
    (hooks:remove! buffers:kill-queries keep)
    (check-equal? '("Parrot is working; stop it and kill the chat? ") (asked-to (lambda () (buffers:kill! b))))
    (check-equal? '(#f #f) (list (buffers:live? b) (memq p (chat/conversation:chats-for #f)))))
  (let* ([p (chat-test/fake-talks:start 'parrot home)] [b (chat/conversation:buffer p)])
    (chat/conversation:show! p)
    (check-equal? '() (asked-to (lambda () (chat-test:run! chat:stop))))
    (check-equal? #f (buffers:live? b))))

(test "what a source has no clause for is refused, naming the agent"
  (chat/conversation:show! (chat-test/fake-talks:start 'parrot home))
  (check-equal? '("Parrot cannot fork" "Parrot cannot clone a session" "Parrot cannot name a session" "Parrot cannot compact a session" "Parrot has no command")
    (map (lambda (command) (car (chat-test:reports-during (lambda () (chat-test:run! command)))))
         (list chat:fork-from chat:clone chat:rename-session chat:compact chat:run-command))))
