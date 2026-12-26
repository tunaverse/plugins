#!tuna
(import (tuna) (test) (test-user) (buffers) (views) (chat) (chat conversation) (chat-test fake-talks) (chat-test fake-agents) (chat-test))

(define reply
  "Here you are.\n\n1. One\n2. Two\n\n| A | B |\n|---|---|\n| `x` | y |\n\n**Python:**\n\n```python\nimport os\n\nprint(1)\n```\n\n```bash\nls\n```\n\nDone.\n")

(define t (chat-test/fake-talks:start 'echo (getenv "HOME")))
(chat-test/fake-talks:add! t 'user "Go on")
(chat/conversation:show! t)
(test-user:settle)

(define (in-prompt) (- (views:point (chat-test:view)) (chat/conversation:prompt-start t)))

(define (stream! prompt)
  (chat/conversation:set-prompt! t prompt)
  (views:set-point! (chat-test:view) (chat/conversation:prompt-start t))
  (let ([before (chat-test/fake-talks:talk-items t)])
    (let loop ([n 1] [lost '()])
      (cond
        [(> n (string-length reply)) (chat-test/fake-talks:talk-items-set! t before) (reverse lost)]
        [else
         (chat-test/fake-talks:talk-items-set! t (append before (list (vector 'streamed 'reply (substring reply 0 n)))))
         (chat/conversation:changed! t)
         (test-user:settle)
         (if (= 0 (in-prompt))
             (loop (+ n 1) lost)
             (begin
               (views:set-point! (chat-test:view) (chat/conversation:prompt-start t))
               (loop (+ n 1) (cons (substring reply (max 0 (- n 12)) n) lost))))]))))

(test "a reply that streams in leaves the cursor in an empty prompt"
  (check-equal? '() (stream! "")))
(test "a reply that streams in leaves the cursor at the start of a prompt with text"
  (check-equal? '() (stream! "draft")))
