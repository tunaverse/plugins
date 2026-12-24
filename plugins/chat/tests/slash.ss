#!tuna
(import (tuna) (test) (test-user) (test-runner) (tables) (chat) (chat source) (chat conversation) (chat slash) (chat-test) (chat-test picking)
        (chat-test fake-talks) (chat-test fake-agents) (chat-test fake-workers))

(define home (getenv "HOME"))

(define t (chat-test/fake-talks:start 'worker home))

(define (send! text)
  (test-user:type! text)
  (let ([reports (chat-test:press! "RET")]) (test-user:settle) reports))

(define (asked) (let ([asked (reverse (chat-test/fake-workers:asked))]) (chat-test/fake-workers:forget!) asked))

(chat/conversation:show! t)

(test "/name, /compact and an action's name take what follows them; alone, /name says the name and /compact gives no instructions"
  (check-equal? '("The session has no name") (send! "/name"))
  (send! "/name  Parser ")
  (check-equal? "Parser" (chat-test/fake-talks:talk-name t))
  (check-equal? '("Parser") (send! "/name"))
  (send! "/compact keep the API")
  (send! "/compact")
  (send! "/wave Ann")
  (send! "/wave")
  (check-equal? '((compact "keep the API") (compact #f) (wave "Ann") (wave "all")) (asked)))

(test "any other text goes to the agent, a / of its own commands among them"
  (send! "/plan the parser")
  (send! "/unknown")
  (send! "say /name")
  (send! "/")
  (check-equal? '((send "/plan the parser") (send "/unknown") (send "say /name") (send "/")) (asked)))

(test "an agent's command wins over a name of the chat's"
  (let ([before chat-test/fake-workers:agent-commands])
    (define (with-compact next t) (cons (chat/source:slash-command "compact" #f) (next t)))
    (advice-add! chat-test/fake-workers:agent-commands with-compact)
    (send! "/compact now")
    (advice-remove! chat-test/fake-workers:agent-commands with-compact)
    (send! "/compact now")
    (check-equal? '((send "/compact now") (compact "now")) (asked))))

(test "a name of the user's own in chat/slash:names runs in every chat"
  (tables:set! chat/slash:names "/where"
    (chat/slash:entry #f (lambda (c argument) (chat/conversation:add-to-prompt! c (string-append home argument)))))
  (send! "/where /x")
  (check-equal? (string-append home "/x") (chat-test:prompt-text t))
  (chat/conversation:set-prompt! t "")
  (tables:remove! chat/slash:names "/where"))

(test "what a source cannot do goes to the agent as text"
  (let ([e (chat-test/fake-talks:start 'echo home)])
    (chat/conversation:show! e)
    (send! "/name X")
    (send! "/clone")
    (check-equal? '((send . "/clone") (send . "/name X")) (chat-test/fake-talks:talk-sent e))
    (chat/conversation:show! t)))

(test "chat:run-command reads one of the agent's commands, by group in the agent's order, then its arguments, and sends it"
  (test-user:press! "C-c C-p /")
  (check-equal? '(("plan" (shadow . "Plans first")) ("commit") ("review" (shadow . "Reviews"))) (chat-test/picking:rows))
  (check-equal? '("Templates" "Templates" "Skills") (chat-test/picking:titles))
  (chat-test/picking:pick! "rev")
  (check-equal? "Arguments for /review (empty for none): " (chat-test:asking))
  (test-user:type! "all of it")
  (test-user:press! "RET")
  (test-user:press! "C-c C-p /")
  (chat-test/picking:pick! "comm")
  (test-user:press! "RET")
  (test-user:settle)
  (check-equal? '((send "/review all of it") (send "/commit")) (asked)))
