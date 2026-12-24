#!tuna
(plugin pi-test)
(import (tuna) (pi client) (hooks) (test-pi) (test-runner))

(define (describe item)
  (cond
    [(pi/client:user-message? item) (list 'user (pi/client:item-key item) (pi/client:item-entry-id item) (pi/client:user-message-text item))]
    [(pi/client:reply? item)
     (list 'reply (pi/client:item-key item) (pi/client:item-entry-id item) (pi/client:reply-stop item)
           (map (lambda (p)
                  (cond
                    [(pi/client:text? p) (list 'text (pi/client:text-string p))]
                    [(pi/client:thinking? p) (list 'thinking (pi/client:thinking-string p))]
                    [else (list 'tool (pi/client:tool-call-name p) (pi/client:tool-call-state p) (pi/client:tool-call-output p))]))
                (pi/client:reply-parts item)))]
    [(pi/client:notice? item) (list 'notice (pi/client:notice-level item) (pi/client:notice-text item))]
    [(pi/client:summary? item) (list 'summary (pi/client:summary-kind item) (pi/client:summary-text item))]
    [(pi/client:extension-message? item) (list 'extension (pi/client:extension-message-type item) (pi/client:extension-message-text item))]
    [(pi/client:shell-command? item) (list 'shell (pi/client:shell-command-line item))]
    [else item]))

(define (fake chat) (test-pi:fake (pi/client:chat-process chat)))

(define (transcript chat) (map describe (pi/client:chat-transcript chat)))

(define (saved-items chat) (filter pi/client:item-entry-id (pi/client:chat-transcript chat)))

(define (idle chat) (test-runner:wait-for-value 'idle (lambda () (pi/client:chat-activity chat))))

;; A chat asks Pi four things as it starts, and a test speaks for Pi only
;; once their answers are taken in.
(define (started directory . session-id)
  (let ([chat (apply pi/client:start directory session-id)])
    (answered (fake chat) 4)
    (idle chat)
    chat))

;; What Pi is told pauses the task that tells it, so a test tells Pi in a
;; task of its own when it must answer for Pi meanwhile. A refusal is the
;; task's value, as a task that ends by a raise is reported.
(define (in-task thunk)
  (spawn-task
    (lambda (restore)
      (guard (c [(pi/client:refused? c) (list 'refused (condition-message c))])
        (thunk)))))

(define (done? t) (eq? (task-state t) 'done))

(define (outcome t) (test-runner:join t))

(define (refusal thunk) (outcome (in-task thunk)))

(define (message-of c)
  (cond
    [(and (format-condition? c) (irritants-condition? c)) (apply format (condition-message c) (condition-irritants c))]
    [(message-condition? c) (condition-message c)]
    [else c]))

(define (reports-during thunk)
  (map message-of (test-runner:reports-during thunk)))

(define (reports-after thunk count)
  (let* ([reported '()] [keep (lambda (next c) (set! reported (cons c reported)))])
    (advice-add! report keep)
    (guard (c [#t (advice-remove! report keep) (raise c)])
      (thunk)
      (test-runner:wait-until (lambda () (>= (length reported) count)) (lambda () (map message-of reported))))
    (advice-remove! report keep)
    (map message-of (reverse reported))))

(define (violation thunk)
  (guard (c [(assertion-violation? c) (list (condition-who c) (condition-message c))])
    (thunk)
    'no-violation))

;; Pi's output reaches a chat in order, so once the hook has seen a text
;; set after some events, the chat has taken those events in.
(define %editor-texts '())

(define %barriers 0)

(define (barrier f)
  (set! %barriers (+ %barriers 1))
  (let ([text (format "barrier ~a" %barriers)])
    (test-pi:say! f (test-pi:ui-request text "set_editor_text" (cons "text" text)))
    (test-runner:wait-until (lambda () (member text %editor-texts)) (lambda () %editor-texts))))

;; Pi's answers reach a chat in order with what it says, so a test that
;; speaks for Pi waits until the answers to what it was asked are taken in.
(define (answered f count)
  (test-runner:wait-until (lambda () (>= (length (test-pi:requests f)) count)) (lambda () (test-pi:requests f)))
  (barrier f))

(define (editor-texts) (remp (lambda (t) (and (> (string-length t) 8) (string=? "barrier " (substring t 0 8)))) (reverse %editor-texts)))

(define %activities '())

(define (activities!)
  (let ([seen (reverse %activities)])
    (set! %activities '())
    seen))

(hooks:add! pi/client:activity-changed (lambda (chat old new) (set! %activities (cons new %activities))))

(hooks:add! pi/client:editor-text-requested (lambda (chat text) (set! %editor-texts (cons text %editor-texts))))
