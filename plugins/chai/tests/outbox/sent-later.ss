#!tuna
(import (tuna) (test) (test-user) (test-runner) (chai-test) (chai client) (chai records) (chat) (chat conversation) (chai) (chat-test))

(chai-test:join-unconfigured!)

(define (said s)
  (map chai/records:message-text (filter chai/records:message? (chai/records:log-items (chai/client:session-log s)))))

(test "the message is listed as not sent while Chai cannot start, and is sent once it can"
  (test-runner:wait-until (lambda () (pair? (chai/client:chats))))
  (let ([s (car (chai/client:chats))])
    (chat/conversation:show! s)
    (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "Chai did not start")))
    (check-equal? '("Not sent yet written and not answered [1 image]") (chai-test:texts "chat-queued"))
    (check (not (chai/client:session-busy? s)))
    (rename-file (string-append (getenv "HOME") "/init.ss.aside") (string-append (getenv "HOME") "/.config/chai/init.ss"))
    (test-user:press! "C-c C-x")
    (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "You said: written and not answered")))
    (chai-test:done s)
    (check-equal? '("before" "written and not answered") (said s))
    (chai-test:waiting-for
      (lambda () (let ([messages (test-user:elements (test-user:screen) "chat-user-message")])
                   (pair? (test-user:elements (car (reverse messages)) "chat-pictures")))))
    (check-equal? '() (chai-test:texts "chat-queued"))
    (check-equal? '() (chai/client:session-outbox s))
    (chai-test:stop-chai!)))
