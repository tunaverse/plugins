#!tuna
(import (tuna) (test) (test-user) (test-runner) (chai-test) (chai client) (chai records) (chai) (chat) (chat conversation) (chat-test)
        (agents) (echo-area) (net) (net unix) (only (json) json->string))

(chai-test:serve!)

;; Another client of the same Chai, such as its terminal one.
(define (ask-chai! . requests)
  (let ([socket (unix-connect (string-append (getenv "XDG_DATA_HOME") "/chai/socket"))])
    (for-each
      (lambda (request) (socket-send socket (string->utf8 (string-append (json->string request) "\n"))))
      requests)
    ;; An answer says that the requests before it were taken.
    (socket-receive socket 4096)
    (socket-close! socket)))

(define (titles) (map agents:title (agents:all)))

(define s (chai-test:started))

(test "a session that asks and has no chat is in the agents list, and opening it shows its chat"
  (ask-chai! (list (cons "do" "create") (cons "number" 1) (cons "session" "elsewhere")
                   (cons "about" (list (cons "folder" (chai-test:work)) (cons "title" "Elsewhere"))))
             (list (cons "do" "send") (cons "number" 2) (cons "session" "elsewhere") (cons "id" "a")
                   (cons "text" (chai-test:script "thank you" (list (chai-test:tool "ask" "question" "Still there?"))))))
  (chai-test:waiting-for (lambda () (member "Elsewhere" (titles))) titles)
  (let ([a (find (lambda (a) (string=? (agents:title a) "Elsewhere")) (agents:all))])
    (chai-test:waiting-for (lambda () (eq? (agents:status a) (agents:status-name waiting))))
    (agents:open a))
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown (chat-test:current)) "Still there?")))
  ;; Chai's notice of it came before the question was listed as waiting.
  (check-equal? #f (chai-test:contains? (or (echo-area:current-message) "") "asks:"))
  (check-equal? 1 (length (filter (lambda (title) (string=? title "Elsewhere")) (titles))))
  (test-user:press! "TAB")
  (test-user:type! "yes")
  (test-user:press! "RET")
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown (chat-test:current)) "thank you"))))

(test "a chat's session is listed once, by its chat"
  (let ([s (chai-test:started)])
    (chai-test:ask-and-wait! s "listed once")
    (chai-test:waiting-for (lambda () (member "listed once" (titles))) titles)
    (check-equal? 1 (length (filter (lambda (title) (string=? title "listed once")) (titles))))))
