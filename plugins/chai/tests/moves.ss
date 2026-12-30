#!tuna
(import (tuna) (test) (test-user) (test-runner) (chai-test) (chai client) (chai records) (chai) (chat) (chat conversation) (chat-test)
        (chat-test pictures))

(chai-test:serve!)

(define s (chai-test:started))

(define (said)
  (map chai/records:message-text (filter chai/records:message? (chai/records:log-items (chai/client:session-log s)))))

(define slow (chai-test:script "slow done" (list (chai-test:tool "bash" "command" "sleep 2"))))

(define (to! text)
  (chat/conversation:show! s)
  (chat-test:at! (chat/conversation:buffer s) text))

(test "editing the second of two messages that were read together keeps the first"
  (chai-test:say! slow)
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "· running")))
  (chai-test:say! "alpha")
  (chai-test:say! "beta")
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "You said: beta")))
  (chai-test:done s)
  (check-equal? (list slow "alpha" "beta") (said))
  (to! "beta\n")
  (test-user:press! "e")
  (chai-test:waiting-for (lambda () (equal? "beta" (chai-test:prompt))))
  (test-user:type! " changed")
  (test-user:press! "RET")
  (chai-test:waiting-for chat-test:asking)
  (test-user:press! "n")
  (chai-test:waiting-for (lambda () (member "beta changed" (said))) said)
  (chai-test:done s)
  (check-equal? (list slow "alpha" "beta changed") (said)))

(test "editing the first of two keeps the second in the prompt"
  (chat/conversation:show! s)
  (chai-test:say! slow)
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "· running")))
  (chai-test:say! "gamma")
  (chai-test:say! "delta")
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "You said: delta")))
  (chai-test:done s)
  (to! "gamma\n")
  (test-user:press! "e")
  (chai-test:waiting-for (lambda () (equal? "gamma" (chai-test:prompt))))
  (test-user:type! " changed")
  (test-user:press! "RET")
  (chai-test:waiting-for chat-test:asking)
  (test-user:press! "n")
  (chai-test:waiting-for (lambda () (member "gamma changed" (said))) said)
  (chai-test:waiting-for (lambda () (equal? "delta" (chai-test:prompt))) chai-test:prompt)
  (chai-test:done s)
  (check (not (member "delta" (said))))
  (chat/conversation:set-prompt! s ""))

(define png
  (bytevector 137 80 78 71 13 10 26 10 0 0 0 13 73 72 68 82 0 0 0 1 0 0 0 1 8 6 0 0 0 31 21 196 137 0 0 0 13 73 68 65 84
    120 218 99 252 255 255 63 3 0 5 254 2 254 167 53 107 22 0 0 0 0 73 69 78 68 174 66 96 130))

(test "a fork before a message with a picture puts its words and its picture in the prompt"
  (chat/conversation:show! s)
  (check-equal? '() (chat-test/pictures:paste! "shot.png" "image/png" png))
  (chai-test:waiting-for (lambda () (pair? (chai-test:texts "chat-attachment"))))
  (chai-test:ask-and-wait! s "with a picture")
  (to! "with a picture\n")
  (test-user:press! "f")
  (chai-test:waiting-for (lambda () (not (eq? s (chat-test:current)))))
  (chai-test:waiting-for (lambda () (equal? "with a picture" (chai-test:prompt))) chai-test:prompt)
  (chai-test:waiting-for (lambda () (= 1 (length (chai-test:texts "chat-attachment"))))))
