#!tuna
(import (tuna) (test) (buffers) (modes) (views) (hooks) (options) (chat) (chat conversation) (chat-test fake-talks) (chat-test fake-agents))

(options:set! views:wrap-lines #f)

(define (wraps? b) (buffers:with-buffer b (views:wrap-lines)))

(test "with views:wrap-lines #f globally, a chat in a mode derived from chat:mode wraps its lines"
  (let ([b (chat/conversation:buffer (chat-test/fake-talks:start 'echo (getenv "HOME")))])
    (check-equal? (list chat-test/fake-agents:mode #t) (list (modes:major-mode b) (wraps? b)))))

(test "a value the user sets in the chat beats chat's, and so does one the configuration sets as the mode changes"
  (let ([b (chat/conversation:buffer (chat-test/fake-talks:start 'echo (getenv "HOME")))])
    (call-as-owner '(repl) (lambda () (buffers:with-buffer b (options:set-local! views:wrap-lines #f))))
    (check-equal? #f (wraps? b)))
  (let ([no-wrap (lambda (b) (when (modes:derived? (modes:major-mode b) chat:mode) (options:set-local! views:wrap-lines #f)))])
    (call-as-owner '(init) (lambda () (hooks:add! modes:major-mode-changed no-wrap)))
    (check-equal? #f (wraps? (chat/conversation:buffer (chat-test/fake-talks:start 'echo (getenv "HOME")))))
    (call-as-owner '(init) (lambda () (hooks:remove! modes:major-mode-changed no-wrap)))))
