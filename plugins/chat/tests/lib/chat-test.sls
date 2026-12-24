#!tuna
(plugin chat-test)
(import (tuna) (chat) (chat conversation) (commands) (keys) (layout) (views) (buffers) (document) (test-user) (test-runner) (options) (ask))

(define %self (current-owner))

(define (view) (layout:selected-view))

(define (current) (views:call-with-view (view) chat/conversation:current))

(define (run! command) (views:call-with-view (view) (lambda () (commands:run command))))

(define (text b)
  (let ([doc (buffers:document b)])
    (buffers:text-between doc 0 (document:length doc))))

(define (shown c) (text (chat/conversation:buffer c)))

(define (prompt-text c)
  (buffers:text-between (buffers:document (chat/conversation:buffer c)) (chat/conversation:prompt-start c) (chat/conversation:prompt-end c)))

(define (message-of c)
  (cond
    [(and (format-condition? c) (irritants-condition? c)) (apply format (condition-message c) (condition-irritants c))]
    [(message-condition? c) (condition-message c)]
    [else c]))

;; What is told in the echo area counts as a report, so a test reads both
;; in one place.
(define (reports-during thunk)
  (let ([told '()])
    (call-as-owner %self
      (lambda () (options:set! ask:message-writer (lambda (text) (set! told (cons text told))))))
    (let ([reports (map message-of (test-runner:reports-during thunk))])
      (call-as-owner %self (lambda () (options:unset! ask:message-writer)))
      (append reports (reverse told)))))

(define (press! keys) (reports-during (lambda () (test-user:press! keys))))

(define (asking)
  (let ([b (buffers:find " *Minibuf*")])
    (and b (let ([t (text b)]) (and (> (string-length t) 0) (substring t 0 (- (string-length t) 1)))))))

(define (raised thunk)
  (guard (c [(not (cancelled? c)) (message-of c)])
    (thunk)
    'nothing))

(define (position-of b string offset)
  (let* ([t (text b)] [n (string-length string)])
    (let loop ([i 0])
      (cond
        [(> (+ i n) (string-length t)) (assertion-violation 'chat-test:position-of "not in the buffer" string)]
        [(string=? (substring t i (+ i n)) string) (document:position (buffers:document b) (+ i offset) (document:unit characters))]
        [else (loop (+ i 1))]))))

(define (at! b string) (views:set-point! (view) (position-of b string 0)))

(define (element class)
  (let ([found (test-user:elements (test-user:screen) class)])
    (and (pair? found) (car found))))

(keys:bind! keys:global "C-c a t" chat:toggle)
(keys:bind! keys:global "C-c a r" chat:add-region)
