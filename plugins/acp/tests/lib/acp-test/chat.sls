#!tuna
(plugin (acp-test chat))
(import (tuna) (options) (tables) (keys) (buffers) (document) (views) (chat) (chat conversation) (acp client) (acp) (test-user) (test-runner) (acp-test)
        (acp-test fake) (chat-test) (rich-text-test page))

(define (shown directory)
  (let ([s (acp-test:started directory)])
    (chat/conversation:show! s)
    (test-user:settle)
    s))

(define (elements class) (test-user:elements (test-user:screen) class))

(define (texts class) (map rich-text-test/page:text (elements class)))

(define (opens class) (map (lambda (e) (and (test-user:element-attribute e "data-open") #t)) (elements class)))

(define (notices)
  (map (lambda (e) (list (test-user:element-attribute e "data-level") (test-user:element-text e))) (elements "chat-notice")))

;; The lines of the question on the screen above its answers. Only what is
;; in view is drawn, so the line at point goes to the top first.
(define (question-lines)
  (views:place! (chat-test:view) (views:point (chat-test:view)) (views:edge start))
  (test-user:settle)
  (let ([questions (elements "chat-question")])
    (if (null? questions)
        '()
        (apply append
          (map (lambda (class) (apply append (map (lambda (e) (map test-user:element-text (test-user:elements e "line")))
                                                  (test-user:elements (car questions) class))))
               '("chat-header" "chat-message" "chat-notice" "chat-removed" "chat-added"))))))

(define (status) (chat:show-status (chat-test:view)))

(define (at! s string) (chat-test:at! (chat/conversation:buffer s) string))

;; The script a test sends the stand-in agent names what it will show, so
;; the drawn text comes after your message that holds it.
(define (last-position-of b string)
  (let* ([t (chat-test:text b)] [n (string-length string)])
    (let loop ([i (- (string-length t) n)])
      (cond
        [(< i 0) (assertion-violation 'acp-test/chat:last-position-of "not in the buffer" string)]
        [(string=? (substring t i (+ i n)) string) (document:position (buffers:document b) i (document:unit characters))]
        [else (loop (- i 1))]))))

(define (at-last! s string) (views:set-point! (chat-test:view) (last-position-of (chat/conversation:buffer s) string)))

(define (to-prompt! s) (views:set-point! (chat-test:view) (chat/conversation:prompt-end s)))

(define (minibuffer-text)
  (let ([b (buffers:find " *Minibuf*")])
    (and b (let ([t (chat-test:text b)]) (substring t 0 (- (string-length t) 1))))))

(define (define-agent! name title . environment)
  (tables:set! acp/client:agents name (acp/client:agent title (acp-test/fake:command) [environment environment])))

(define (requests s method)
  (filter (lambda (m) (equal? method (cdr (assoc "method" m))))
          (filter (lambda (m) (assoc "method" m)) (acp-test/fake:received (acp-test:agent-pid s)))))

(acp-test:use-fake!)

(options:set! acp:agent 'fake)

(keys:bind! keys:global "C-c a a" acp:open)
