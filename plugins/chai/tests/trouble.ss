#!tuna
(import (tuna) (test) (test-user) (test-runner) (chai-test) (chai client) (chai records) (chai) (chat) (chat conversation) (chat-test)
        (options) (chat-test picking))

(chai-test:serve!)

(define (screen) (test-user:element-text (test-user:screen)))

(define (on-screen part) (chai-test:waiting-for (lambda () (chai-test:contains? (screen) part))))

(define (show-new!)
  (let ([s (chai/client:start (chai-test:work))])
    (chat/conversation:show! s)
    (test-user:settle)
    s))

(define (press-trouble-button!)
  (test-user:click-element!
    (car (apply append (map (lambda (n) (test-user:elements n "ui-button")) (test-user:elements (test-user:screen) "chat-notice"))))))

(test "without the program the chat says where to get it, and keeps the message"
  (options:set! chai/client:command (list "no-such-chai"))
  (let ([s (show-new!)])
    (on-screen "Chai is not installed")
    (on-screen "github.com/tunaverse/chai")
    (chai-test:say! "kept")
    (on-screen "Chai is not installed: there is no program no-such-chai")
    (chai-test:waiting-for (lambda () (equal? "kept" (chai-test:prompt))))
    (options:set! chai/client:command (list (chai-test:program)))
    (press-trouble-button!)
    (chai-test:waiting-for (lambda () (chai/client:connected?)))
    (chai-test:waiting-for (lambda () (not (chai-test:contains? (screen) "Try again"))))
    (chai-test:done-with! s)))

(test "a Chai that cannot start says why, as when it has no configuration"
  (chai-test:stop-chai!)
  (let ([init (string-append (getenv "HOME") "/.config/chai/init.ss")])
    (rename-file init (string-append init ".aside"))
    (show-new!)
    (on-screen "Chai did not start")
    (on-screen "Copy init.example.ss there")
    (rename-file (string-append init ".aside") init)
    (press-trouble-button!)
    (chai-test:waiting-for (lambda () (chai/client:connected?)))))

(test "with no model the chat says so and offers to choose one, and keeps a message until then"
  (chai-test:stop-chai!)
  (chai-test:configure! "(import (anthropic))" "(options:set! anthropic:key '(command \"echo none\"))" "(options:set! models:model #f)")
  (let ([s (show-new!)])
    (chai-test:waiting-for (lambda () (chai/client:connected?)))
    (on-screen "No model is set")
    (chai-test:say! "nobody to answer")
    (on-screen "no model is set")
    (chai-test:waiting-for (lambda () (equal? "nobody to answer" (chai-test:prompt))))
    (press-trouble-button!)
    (chat-test/picking:settled)
    (check (exists (lambda (text) (chai-test:contains? text "anthropic/claude")) (chat-test/picking:texts)))
    (test-user:press! "C-g")
    (chai-test:configure!)
    (test-user:press! "C-c C-p X")
    (chai-test:waiting-for (lambda () (equal? "stand-in/stand-in" (chai/client:model-of s))))
    (test-user:press! "RET")
    (on-screen "You said: nobody to answer")))

(test "with no key and no account the chat offers to sign in"
  (chai-test:stop-chai!)
  (chai-test:configure! "(options:set! models:model #f)")
  (let ([s (show-new!)])
    (on-screen "Chai has no model. Sign in to a vendor")
    (press-trouble-button!)
    (on-screen "Chai accounts")
    (on-screen "Continue with ChatGPT")))
