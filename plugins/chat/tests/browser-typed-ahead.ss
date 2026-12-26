#!tuna
(import (tuna) (test) (test-user) (test-browser) (cdp) (cdp page) (keys) (views) (chat) (chat conversation)
        (chat-test fake-talks) (chat-test fake-agents) (chat-test) (views-test settled) (views-test previews))

(define page (test-browser:open (page-options [width 1000] [height 700]) views-test/previews:script))

(views-test/settled:evaluate page views-test/settled:install-js)

(define talk #f)

(define (press! key held)
  (test-browser:call (lambda () (page-press! page key held))))

;; Text a phone swipes in or dictates, or an input method commits, comes
;; from the browser with no key.
(define (insert! text)
  (test-browser:call (lambda () (cdp-call (page-session page) "Input.insertText" (list (cons "text" text))))))

(define ways
  (list (lambda () (for-each (lambda (key) (press! key (modifiers))) '("t" "y" "p" "e" "d")))
        (lambda () (insert! "typed"))
        (lambda () (for-each insert! '("ty" "pe" "d")))))

(define (show! prompt prepare!)
  (set! talk (chat-test/fake-talks:start 'echo (getenv "HOME")))
  (chat/conversation:show! talk)
  (chat/conversation:set-prompt! talk prompt)
  (views:set-point! (chat-test:view) (chat/conversation:prompt-end talk))
  (prepare!)
  (views-test/settled:settle! page (views:id (chat-test:view))))

;; What the prompt holds and what was reported after each way of typing
;; behind the command, on a fast connection and on a slow one.
(define (typed-behind prompt prepare! command!)
  (map (lambda (way delay)
         (show! prompt prepare!)
         (views-test/previews:delay! page delay)
         (let ([reports (chat-test:reports-during
                          (lambda ()
                            (command!)
                            (way)
                            (views-test/previews:wait-for-inputs! page (chat-test:view))))])
           (views-test/previews:delay! page 0)
           (cons (chat-test:prompt-text talk) reports)))
    (append ways ways) '(0 0 0 300 300 300)))

(define (six v) (make-list 6 v))

(define (return!) (press! "Enter" (modifiers)))

(test "what is typed behind a send goes in the emptied prompt, wherever in the message point was"
  (check-equal? (six '("typed")) (typed-behind "Reply ok" void return!))
  (check-equal? '((send . "Reply ok")) (chat-test/fake-talks:talk-sent talk))
  (check-equal? (six '("typed")) (typed-behind "Reply ok" (lambda () (test-user:press! "C-b C-b C-b")) return!)))

(test "what is typed behind M-p goes after the message it brings back"
  (check-equal? (six '("Reply oktyped")) (typed-behind "draft" void (lambda () (press! "p" (modifiers alt))))))

(test "what is typed behind a slash command goes in the emptied prompt"
  (check-equal? (six '("typed")) (typed-behind "/name Parser" void return!)))

(test "what is typed behind C-c C-k goes where point is in the prompt with the queue given back, however it is typed"
  (let ([typed (typed-behind "draft"
                 (lambda ()
                   (chat-test/fake-talks:working! talk #t)
                   (chat-test/fake-talks:queue! talk '("queued") '()))
                 (lambda ()
                   (press! "c" (modifiers control))
                   (press! "k" (modifiers control))))])
    (check-equal? (string-length "typedqueued\ndraft") (string-length (caar typed)))
    (check-equal? (six (car typed)) typed)))

(test "what is typed behind the RET that answers a question's field goes in the prompt"
  (let ([typed (typed-behind ""
                 (lambda ()
                   (chat-test/fake-talks:ask! talk 0 "Which?" 'field)
                   (test-user:settle)
                   (chat-test:at! (chat/conversation:buffer talk) "Which?")
                   (test-user:press! "TAB")
                   (test-user:type! "answer"))
                 return!)])
    (check-equal? (six '("typed")) typed)
    (check-equal? '((0 . "answer")) (chat-test/fake-talks:talk-answered talk))))
