#!tuna
(plugin (chat-test fake-talks))
(import (hooks))

(hooks:define-hook changed "Called with a talk whenever it changes.")

(define-record-type talk
  (fields kind directory (mutable session) (mutable items) (mutable questions) (mutable working?) (mutable sent)
          (mutable answered) (mutable queue) (mutable above) (mutable below) (mutable exited?) (mutable restarts)
          (mutable name) (mutable doing) (mutable turn) (mutable subagents) (mutable views))
  (protocol
    (lambda (new)
      (lambda (kind directory session)
        (new kind directory session '() '() #f '() '() '(() . ()) '() '() #f 0 #f #f #f '() #f)))))

(define %talks '())

(define %started 0)

(define (start kind directory)
  (set! %started (+ %started 1))
  (let ([t (make-talk kind directory (string-append (symbol->string kind) "-" (number->string %started)))])
    (set! %talks (append %talks (list t)))
    (changed t)
    t))

;; A talk that is not live, such as a subagent's.
(define (hidden kind directory)
  (set! %started (+ %started 1))
  (make-talk kind directory (string-append (symbol->string kind) "-" (number->string %started))))

(define (of-kind kind) (lambda (v) (and (talk? v) (eq? (talk-kind v) kind))))

(define (live kind) (lambda () (filter (of-kind kind) %talks)))

(define (add! t kind text)
  (talk-items-set! t (append (talk-items t) (list (vector (length (talk-items t)) kind text))))
  (changed t))

(define (forget-items! t n)
  (talk-items-set! t (list-head (talk-items t) n))
  (changed t))

(define (reply! t text) (add! t 'reply text))

(define (ask! t id title answers)
  (talk-questions-set! t (append (talk-questions t) (list (list id title answers))))
  (changed t))

(define (working! t working?)
  (talk-working?-set! t working?)
  (changed t))

(define (works-on! t doing)
  (talk-doing-set! t doing)
  (working! t #t))

(define (turn-ends! t turn)
  (talk-turn-set! t turn)
  (working! t #f))

(define (name! t name)
  (talk-name-set! t name)
  (changed t))

(define (subagents! t subagents)
  (talk-subagents-set! t subagents)
  (changed t))

(define (queue! t steering follow-ups)
  (talk-queue-set! t (cons steering follow-ups))
  (changed t))

(define (move! t session)
  (talk-session-set! t session)
  (changed t))

(define (end! t)
  (set! %talks (remq t %talks))
  (changed t))

(define (exited! t exited?)
  (talk-exited?-set! t exited?)
  (changed t))
