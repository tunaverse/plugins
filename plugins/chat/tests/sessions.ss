#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (buffers) (views) (layout) (files) (chat) (chat source) (chat conversation) (chat picker)
        (chat-test) (chat-test picking) (chat-test fake-talks) (chat-test fake-agents) (chat-test fake-workers))

(define home (getenv "HOME"))

(define (saved id title . options)
  (define (option name) (let ([p (assq name options)]) (and p (cdr p))))
  (chat/source:saved-session
    [id id] [title title] [value id] [named? (option 'named?)] [updated (option 'updated)] [messages (option 'messages)]))

(define (local-time year month day) (date->time-utc (make-date 0 0 0 10 day month year (date-zone-offset (current-date)))))

(chat-test/fake-workers:save!
  (saved "w" "just words\nand more" (cons 'updated (local-time 2020 1 2)) '(messages . 2))
  (saved "g" "Alpha again" '(named? . #t))
  (saved "a" "Alpha" '(named? . #t) '(messages . 1)))

(define t (chat-test/fake-talks:start 'worker home))

(define (asked) (let ([asked (reverse (chat-test/fake-workers:asked))]) (chat-test/fake-workers:forget!) asked))

(chat/conversation:show! t)

(define listed '(("just words" (shadow . "2020 Jan 02") (shadow . "2 messages")) ("Alpha again") ("Alpha" (shadow . "1 message"))))

(test "C-c C-r lists the folder's sessions, the last active first, each with its age and length; the keys change names and order, and what was typed stays"
  (test-user:press! "C-c C-r")
  (check-equal? listed (chat-test/picking:rows))
  (check-equal? "Resume session (~, recent): " (chat-test:asking))
  (test-user:press! "C-c C-n")
  (check-equal? '("Alpha again" "Alpha") (chat-test/picking:texts))
  (test-user:type! "Al")
  (check-equal? '("Alpha again" "Alpha") (chat-test/picking:texts))
  (test-user:press! "C-c C-s")
  (check-equal? '("Alpha" "Alpha again") (chat-test/picking:texts))
  (check-equal? "Resume session (~, best match, named): Al" (chat-test:asking))
  (test-user:press! "C-g"))

(test "how the list was shown last is how it begins; chat/picker:sessions says otherwise"
  (test-user:press! "C-c C-r")
  (check-equal? "Resume session (~, best match, named): " (chat-test:asking))
  (test-user:press! "C-g")
  (options:set! chat/picker:sessions '())
  (test-user:press! "C-c C-r")
  (check-equal? listed (chat-test/picking:rows))
  (test-user:press! "C-g"))

(test "RET goes on in the session in this chat, the prompt kept"
  (let ([b (chat/conversation:buffer t)])
    (test-user:type! "draft")
    (test-user:press! "C-c C-r")
    (chat-test/picking:pick! "just")
    (check-equal? (list (list 'resume "worker-1" home "w")) (asked))
    (let ([new (chat-test:current)])
      (check-equal? '("w" "draft") (list (chat-test/fake-talks:talk-session new) (chat-test:prompt-text new)))
      (check (eq? b (chat/conversation:buffer new)))
      (check-equal? #f (memq t (chat/conversation:chats-for #f)))
      (chat/conversation:set-prompt! new ""))))

(test "a session that has a chat is shown there, and nothing is asked of the agent"
  (let ([w (chat-test:current)])
    (layout:switch-to-buffer (buffers:make "elsewhere" "x\n"))
    (chat-test/fake-talks:start 'worker home)
    (let ([other (car (reverse (chat/conversation:chats-for #f 'chat-test/fake-workers:worker)))])
      (chat/conversation:show! other)
      (test-user:press! "C-c C-r")
      (chat-test/picking:pick! "just")
      (check-equal? (list w '()) (list (chat-test:current) (asked))))))

(test "/resume takes a title at once; other text starts the read with it, the last active first"
  (let ([w (chat-test:current)])
    (test-user:type! "/resume Alpha")
    (test-user:press! "RET")
    (test-user:settle)
    (check-equal? "a" (chat-test/fake-talks:talk-session (chat-test:current)))
    (asked)
    (test-user:type! "/resume Al")
    (test-user:press! "RET")
    (check-equal? '("Al" ("Alpha again" "Alpha")) (list (chat-test/picking:input) (chat-test/picking:texts)))
    (test-user:press! "C-g")))

(test "outside a chat, resuming asks which agent only when several keep sessions, and starts a chat"
  (let ([before (length (chat/conversation:chats-for #f))])
    (call-with-output-file (string-append home "/n.txt") (lambda (p) (put-string p "n\n")))
    (layout:switch-to-buffer (files:visit (string-append home "/n.txt")))
    (chat-test/fake-workers:save! (saved "z" "Zeta"))
    (spawn-task (lambda (restore) (chat-test:run! chat:resume)))
    (test-user:settle)
    (check-equal? '("Zeta") (chat-test/picking:texts))
    (test-user:press! "RET")
    (test-user:settle)
    (check-equal? (list (list 'resume #f (string-append home "/") "z")) (asked))
    (check-equal? (list (+ before 1) "z") (list (length (chat/conversation:chats-for #f)) (chat-test/fake-talks:talk-session (chat-test:current))))))

(test "a folder without sessions, and an agent that keeps none, are refused"
  (chat-test/fake-workers:save!)
  (check-equal? (list (string-append "no saved session in " home "/")) (chat-test:press! "C-c C-r"))
  (let ([e (chat-test/fake-talks:start 'echo home)] [z (chat-test:current)])
    (chat/conversation:show! e)
    (check-equal? '("Echo cannot resume a session") (chat-test:press! "C-c C-r"))
    (chat/conversation:show! z)))
