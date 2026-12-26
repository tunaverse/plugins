#!tuna
(plugin agents-test)
(import (agents) (ask) (options) (buffers) (hooks) (files))

(define %done '())

(define (note! what) (set! %done (cons what %done)))

(define (take-done!) (let ([all (reverse %done)]) (set! %done '()) all))

(define %resume #f)

(define (ending?) (and %resume #t))

(define (go-on!) (%resume void) (set! %resume #f))

(agents:define-source source
  (open (lambda (key)
          (note! (list 'open key))
          (when (equal? key "broken") (error 'agents-test "cannot open"))
          (not (equal? key "nothing left"))))
  (stop (lambda (key) (note! (list 'stop key))))
  (end (lambda (key)
         (note! (list 'end key))
         (when (equal? key "broken") (error 'agents-test "cannot end"))
         (when (equal? key "pauses") (suspend (lambda (resume) (set! %resume resume))))
         (unless (equal? key "slow") (agents:gone! source key))))
  (answer (lambda (key id value) (note! (list 'answer key id value))))
  ;; The subagent keyed "shown" alone can be opened on its own.
  (open-subagent (lambda (key keys)
                   (and (equal? keys '("shown"))
                        (begin (note! (list 'open-subagent key keys)) #t)))))

(define (time ms) (make-time 'time-utc (* 1000000 (mod ms 1000)) (div ms 1000)))

(define (now) (let ([t (current-time 'time-utc)]) (+ (* 1000 (time-second t)) (div (time-nanosecond t) 1000000))))

(define home (getenv "HOME"))

;; Each agent of a test starts here, since the turn its first facts hold
;; ended before they were told.
(define started (time (now)))

(define %last-end 0)

;; Ends in a test come faster than the clock's milliseconds, and an end is
;; told from the one before by its time.
(define (next-end!)
  (set! %last-end (max (now) (+ %last-end 1)))
  (time %last-end))

(define finished
  (case-lambda
    [() (finished #f)]
    [(message) (agents:turn (agents:outcome finished) (next-end!) message)]))

(define failed
  (case-lambda
    [() (failed #f)]
    [(message) (agents:turn (agents:outcome failed) (next-end!) message)]))

(define (cancelled) (agents:turn (agents:outcome cancelled) (next-end!)))

(define-syntax facts
  (syntax-rules ()
    [(_ name clause ...) (agents:facts [title name] [program "Fake"] [folder home] [started started] clause ...)]))

(define-syntax idle
  (syntax-rules () [(_ name clause ...) (facts name [activity (agents:activity idle)] clause ...)]))

(define-syntax working
  (syntax-rules () [(_ name clause ...) (facts name [activity (agents:activity working)] clause ...)]))

(define (tell! key f)
  (agents:tell! source key f)
  (agent key))

(define (agent key) (agents:agent source key))

(define yes-or-no (list (ask:option "y" "Yes" #t) (ask:option "n" "No" #f)))

(define (titles agents) (map agents:title agents))

(define %statuses '())

(define (take-statuses!) (let ([all (reverse %statuses)]) (set! %statuses '()) all))

(define %messages '())

(define (take-messages!) (let ([all (reverse %messages)]) (set! %messages '()) all))

(define (forget-all!)
  ;; A subagent's failure stays until it is opened, so what has gone is
  ;; looked at again.
  (for-each (lambda (a)
              (let ([key (cadr (agents:id a))])
                (agents:mark-seen! a)
                (agents:gone! source key)
                (let ([left (agents:agent source key)]) (when left (agents:mark-seen! left)))))
    (agents:all))
  (take-done!)
  (take-statuses!)
  (take-messages!)
  (void))

(hooks:add! agents:status-changed
  (lambda (a old new) (set! %statuses (cons (list (agents:title a) old new) %statuses))))

(options:set! ask:message-writer (lambda (text) (set! %messages (cons text %messages))))
