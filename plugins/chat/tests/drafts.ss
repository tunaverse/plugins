#!tuna
(import (tuna) (test) (test-user) (options) (keys) (commands) (buffers) (views) (ask) (files) (chat) (chat conversation) (chat-test fake-talks) (chat-test fake-agents)
        (chat-test))

(define home (getenv "HOME"))

(define (drafts) (chat-test/fake-agents:echo-drafts))

(define e (chat-test/fake-talks:start 'echo home))

(define e-session (chat-test/fake-talks:talk-session e))

(commands:define-command (kill-chat) "Kills the current buffer." (buffers:kill! (views:buffer (views:current))))

(keys:bind! keys:global "C-c k" kill-chat)

(test "an unsent prompt is saved data, by the chat's session"
  (chat/conversation:show! e)
  (test-user:type! "unsent")
  (check-equal? (list (cons e-session "unsent")) (drafts)))

(test "killing a chat with an unsent prompt asks nothing: the draft is kept, then the source's kill runs"
  (let ([asked '()] [b (chat/conversation:buffer e)])
    (options:set! ask:y-or-n-reader (lambda (question) (set! asked (cons question asked)) #f))
    (check-equal? #t (buffers:modified? b))
    (test-user:press! "C-c k")
    (check-equal? '() asked)
    (check-equal? #f (buffers:live? b))
    (check-equal? #f (memq e ((chat-test/fake-talks:live 'echo))))
    (check-equal? "unsent" (cdr (assoc e-session (drafts))))
    (options:unset! ask:y-or-n-reader)))

(test "killing a chat whose agent works asks first, and keeps the chat on no"
  (let* ([t (chat-test/fake-talks:start 'echo home)] [asked '()] [answer #f] [b (chat/conversation:buffer t)])
    (options:set! ask:y-or-n-reader (lambda (question) (set! asked (cons question asked)) answer))
    (chat/conversation:show! t)
    (chat-test/fake-talks:working! t #t)
    (test-user:press! "C-c k")
    (check-equal? '("Echo is working; stop it and kill the chat? ") asked)
    (check-equal? #t (buffers:live? b))
    (check-equal? #t (and (memq t ((chat-test/fake-talks:live 'echo))) #t))
    (set! answer #t)
    (test-user:press! "C-c k")
    (check-equal? 2 (length asked))
    (check-equal? #f (buffers:live? b))
    (check-equal? #f (memq t ((chat-test/fake-talks:live 'echo))))
    (options:unset! ask:y-or-n-reader)))

(test "a chat its source ends while the agent works goes without a question"
  (let* ([t (chat-test/fake-talks:start 'echo home)] [asked '()] [b (chat/conversation:buffer t)])
    (options:set! ask:y-or-n-reader (lambda (question) (set! asked (cons question asked)) #f))
    (chat-test/fake-talks:working! t #t)
    (test-user:settle)
    (chat-test/fake-talks:end! t)
    (test-user:settle)
    (check-equal? '() asked)
    (check-equal? #f (buffers:live? b))
    (options:unset! ask:y-or-n-reader)))

(define other (chat-test/fake-talks:start 'echo home))

(test "a draft is its session's, so it outlives its chat: another chat's prompt edits leave it"
  (chat/conversation:show! other)
  (test-user:type! "x")
  (check-equal? '("x" "unsent") (map cdr (drafts))))

(test "the prompt keeps its text when its chat moves to another session, so the draft moves, and the session left keeps no copy"
  (let ([left (chat-test/fake-talks:talk-session other)])
    (chat-test/fake-talks:move! other "s-new")
    (test-user:settle)
    (check-equal? "x\n" (chat-test:shown other))
    (check-equal? '(#f ("s-new" . "x")) (list (assoc left (drafts)) (assoc "s-new" (drafts))))
    (chat/conversation:set-prompt! other "")
    (test-user:settle)
    (check-equal? '("unsent") (map cdr (drafts)))))

(test "a draft moves with its chat to the chat's next session"
  (chat/conversation:show! other)
  (test-user:type! "kept")
  (chat-test/fake-talks:move! other "s-after")
  (test-user:settle)
  (check-equal? '(#f ("s-after" . "kept")) (list (assoc "s-new" (drafts)) (assoc "s-after" (drafts)))))

(test "a chat killed in the batch it moves into a session that keeps a draft saves that draft before its own prompt's text"
  (let ([b (chat/conversation:buffer other)])
    (chat-test/fake-talks:move! other e-session)
    (buffers:kill! b)
    (test-user:settle)
    (check-equal? '("unsent\nkept" #f) (list (cdr (assoc e-session (drafts))) (assoc "s-after" (drafts))))))

(test "opening a session again puts its draft back in the prompt, before the text there"
  (let ([third (chat-test/fake-talks:start 'echo home)])
    (chat/conversation:show! third)
    (test-user:type! "typed")
    (chat-test/fake-talks:move! third e-session)
    (test-user:settle)
    (check-equal? "unsent\nkept\ntyped\n" (chat-test:shown third))
    (check-equal? "unsent\nkept\ntyped" (cdr (assoc e-session (drafts))))))
