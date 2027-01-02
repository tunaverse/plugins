#!tuna
(import (tuna) (test) (test-user) (test-runner) (chai-test) (chai client) (chai records) (chai) (chat) (chat conversation) (chat-test)
        (chat-test picking) (only (json) json->string))

(chai-test:serve! "(import (openai))" "(options:set! openai:key '(command \"echo none\"))")

(define s (chai-test:started))

;; What `chai login chatgpt NAME` leaves, without asking OpenAI. An account
;; that was signed out of keeps its file, without its tokens.
(define (account! name signed-in?)
  (let ([file (string-append (getenv "XDG_DATA_HOME") "/chai/chatgpt/" name)])
    (chai-test:write-file! (string-append file ".json")
      (json->string (cons (cons "subject" name) (if signed-in? '(("refresh_token" . "none")) '()))))
    (chai-test:write-file! (string-append file ".models.json")
      (json->string
        `(("chatgpt" . (("gpt-plan" ("window" . 100000)) (,(string-append "gpt-plan@" name) ("window" . 100000)))))))))

(define (offered)
  (test-user:press! "C-c C-m")
  (chai-test:waiting-for (lambda () (member "openai/gpt-4o" (chat-test/picking:texts))))
  (let ([texts (list-sort string<? (chat-test/picking:texts))])
    (test-user:press! "C-g")
    (filter (lambda (name) (chai-test:contains? name "chatgpt/")) texts)))

(define (choose! name)
  (test-user:press! "C-c C-m")
  (chai-test:waiting-for (lambda () (member name (chat-test/picking:texts))))
  (chat-test/picking:pick! name))

(define (screen) (test-user:element-text (test-user:screen)))

(chai-test:ask-and-wait! s "hello")

(test "a ChatGPT model is listed once with one account, which the mode line names when it is chosen"
  (check-equal? '() (offered))
  (account! "home" #t)
  (check-equal? '("chatgpt/gpt-plan") (offered))
  (choose! "chatgpt/gpt-plan")
  (chai-test:waiting-for (lambda () (chai-test:contains? (screen) "gpt-plan@home"))))

(test "with several accounts each is listed with its own, and one that is signed out of says which command signs in"
  (account! "work" #f)
  (check-equal? '("chatgpt/gpt-plan@home" "chatgpt/gpt-plan@work") (offered))
  (choose! "chatgpt/gpt-plan@work")
  (chai-test:waiting-for (lambda () (chai-test:contains? (screen) "chai login chatgpt work")))
  (check (chai-test:contains? (screen) "gpt-plan@home")))

(test "a turn whose sign-in has ended says which command signs in again"
  (account! "home" #f)
  (chai-test:say! "go on")
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "chai login chatgpt home"))))
