#!tuna
(import (tuna) (test) (test-user) (test-runner) (chai-test) (chai client) (chai records) (chat) (chat conversation) (chai))

(chai-test:join!)

(define (times text part)
  (let loop ([i 0] [n 0])
    (cond
      [(> (+ i (string-length part)) (string-length text)) n]
      [(string=? (substring text i (+ i (string-length part))) part) (loop (+ i 1) (+ n 1))]
      [else (loop (+ i 1) n)])))

(test "the chat comes back with its draft, goes on, and holds each message once"
  (test-runner:wait-until (lambda () (pair? (chai/client:chats))))
  (let ([s (car (chai/client:chats))])
    (chat/conversation:show! s)
    (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "after all")))
    (chai-test:done s)
    (check-equal? 1 (times (chai-test:shown s) "after all\n"))
    (check-equal? 1 (times (chai-test:shown s) "bash sleep 2"))
    (check-equal? "unsent words" (chai-test:prompt))))
