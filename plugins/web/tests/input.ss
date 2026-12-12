(import (tuna) (test) (test-runner) (web) (hooks) (tables) (timers) (web-test http) (web-test handlers))

(web-test/http:use-url! (lambda () (web:url)))
(test-runner:wait-until (lambda () (web:url)))

(define log '())
(define (note! x) (set! log (cons x log)))
(define (taken!) (let ([l (reverse log)]) (set! log '()) l))

(define p (web-test/http:page))

(define note '(("type" . "note")))

(define (noted text) (list (cons "type" "note") (cons "text" text)))

;; An event says which it is by its number, unless it carries a text.
(tables:set! web:input-handlers "note"
  (lambda (client item) (note! (cdr (or (assoc "text" item) (assoc "n" item))))))

;; A test that sends a number ahead of a missing one holds the clock, so
;; the wait for the missing one lasts until the test moves the time. No
;; winder holds it: a winder's after thunk runs at each pause of the test.
(define (with-clock-held thunk)
  (timers:hold-clock!)
  (thunk)
  (timers:release-clock!))

;; What a timer posts runs in a batch after the one the time moved in.
(define (advance! seconds)
  (timers:advance! seconds)
  (test-runner:wait-for-batch))

(test "events run in the order their client numbered them, whatever order they arrive in, and a copy of one is dropped"
  (with-clock-held
    (lambda ()
      (check-equal? '(204 204 204 204 204 204 204)
        (web-test/http:send-numbered-all! p (map (lambda (n) (cons n note)) '(3 1 2 2 5 4 1))))
      (check-equal? '(1 2 3 4 5) (taken!)))))

(test "an event ahead of a missing number waits for it"
  (with-clock-held
    (lambda ()
      (check-equal? 204 (web-test/http:send-numbered! p 7 note))
      (test-runner:wait-for-batch)
      (check-equal? '() (taken!))
      (check-equal? 204 (web-test/http:send-numbered! p 6 note))
      (check-equal? '(6 7) (taken!)))))

(test "a missing number is passed over a tenth of a second after an event ahead of it came, and is dropped and counted if it comes late"
  (let ([late (web:late-events)])
    (with-clock-held
      (lambda ()
        (check-equal? '(204 204) (web-test/http:send-numbered-all! p (list (cons 10 note) (cons 12 note))))
        (advance! 0.09)
        (check-equal? '() (taken!))
        (advance! 0.02)
        (check-equal? '(10) (taken!))
        (advance! 0.11)
        (check-equal? '(12) (taken!))))
    (check-equal? late (web:late-events))
    (check-equal? '(204 204) (web-test/http:send-numbered-all! p (list (cons 9 note) (cons 11 note))))
    (check-equal? 204 (web-test/http:send-numbered! p 13 note))
    (check-equal? '(13) (taken!))
    (check-equal? (+ late 2) (web:late-events))))

(test "every post that passes the checks gets 204, whatever it holds, and an event without a client or a number from 1 runs nowhere"
  (check-equal? '(204 204 204 204 204)
    (map (lambda (body) (web-test/http:status (web-test/http:post "/input" '() body)))
         '("not json" "[1, 2]" "{\"client\": \"nobody\", \"event\": {\"type\": \"note\", \"n\": 1}}"
           "{\"event\": {\"type\": \"note\", \"n\": 1}}" "{\"client\": 7, \"applied\": \"1\", \"event\": [1]}")))
  (check-equal? 204 (web-test/http:send-numbered! p 0 note))
  (check-equal? 204 (web-test/http:send-numbered! p 14.0 note))
  (test-runner:wait-for-batch)
  (check-equal? '() (taken!)))

(test "a handler gets the client and the event, its number included"
  (tables:set! web:input-handlers "echo" (lambda (client item) (note! (list client item))))
  (check-equal? 204 (web-test/http:send-numbered! p 14 '(("type" . "echo") ("text" . "hi"))))
  (let ([seen (car (taken!))])
    (check (web:client? (car seen)))
    (check-equal? '(("type" . "echo") ("text" . "hi") ("n" . 14)) (cadr seen))))

(test "a handler runs as the owner whose entry is in effect: a test file's, or a module's"
  (tables:set! web:input-handlers "owner" (lambda (client item) (note! (current-owner))))
  (web-test/http:send! p '(("type" . "owner")))
  (check-equal? (list (current-owner)) (taken!))
  (web-test/http:send! p '(("type" . "module-owner")))
  (check-equal? '(web-test handlers) (web-test/handlers:owner)))

(test "a handler that raises is reported as its module's, and the next item runs"
  (let ([reported (test-runner:reports-during
                    (lambda ()
                      (check-equal? '(204 204)
                        (web-test/http:send-all! p (list '(("type" . "module-fail")) (noted "next"))))
                      (test-runner:wait-for-batch)))])
    (check-equal? 1 (length reported))
    (check-equal? '(car "~s is not a pair") (list (condition-who (car reported)) (condition-message (car reported)))))
  (check-equal? '("next") (taken!)))

(test "an item whose type has no handler is skipped, with one report per type"
  (let ([reported (test-runner:reports-during
                    (lambda ()
                      (check-equal? '(204 204 204 204)
                        (web-test/http:send-all! p
                          (list '(("type" . "nothing")) '(("type" . "nothing")) '(("text" . "untyped")) (noted "after"))))
                      (test-runner:wait-for-batch)))])
    (check-equal? '((web:input-handlers "no handler for items of type ~s" ("nothing"))
                    (web:input-handlers "no handler for items of type ~s" (#f)))
                  (map (lambda (c) (list (condition-who c) (condition-message c) (condition-irritants c))) reported))
    (check (for-all warning? reported)))
  (check-equal? '("after") (taken!)))

(define spinning #f)

;; The spinning item holds the main thread, so the quits are sent from a
;; thread of its own once it spins, as a page's would come.
(define (send-while-spinning! type quits)
  (set! spinning #f)
  (test-runner:join
    (fork-task
      (lambda (restore)
        (let ([first (web-test/http:send! p (list (cons "type" type)))])
          (test-runner:wait-until (lambda () spinning))
          (cons first (map (lambda (quit) (web-test/http:send! p quit)) quits)))))))

(define quit-item '(("type" . "keyboard-quit")))

(define (quit-event? event) (equal? "keyboard-quit" (cdr (assoc "type" event))))

(tables:set! web:input-handlers "keyboard-quit" (lambda (client item) (note! 'quit-ran)))

(define sender #f)

(tables:set! web:input-handlers "who" (lambda (client item) (set! sender client)))

(define (client-of page)
  (web-test/http:send! page '(("type" . "who")))
  sender)

(define c (client-of p))

(test "an event the client's quit test accepts cancels the command running when it arrives, then runs in its turn"
  (web:set-quit-test! c quit-event?)
  (tables:set! web:input-handlers "spin" (lambda (client item) (set! spinning (current-task)) (let loop () (loop))))
  (let ([reported (test-runner:reports-during
                    (lambda () (check-equal? '(204 204) (send-while-spinning! "spin" (list quit-item))) (test-runner:wait-for-batch)))])
    (check-equal? '() reported))
  (check-equal? '(cancelled quit) (call-with-values (lambda () (join-task spinning)) list))
  (check-equal? '(quit-ran) (taken!)))

(test "a command that holds cancels off is stopped by the second quit, as the first waits behind it"
  (let ([spun #f])
    (tables:set! web:input-handlers "masked-spin"
      (lambda (client item)
        (set! spun (current-task))
        (call-with-cancellation-masked (lambda (restore) (set! spinning (current-task)) (let loop () (loop))))))
    (check-equal? '(204 204 204) (send-while-spinning! "masked-spin" (list quit-item quit-item)))
    (test-runner:wait-for-batch)
    (check-equal? 'stopped (let-values ([(how detail) (join-task spun)]) how))
    (check-equal? '(quit-ran quit-ran) (taken!))
    (check-equal? 204 (web-test/http:send! p quit-item))
    (test-runner:wait-for-batch)
    (check-equal? '(quit-ran) (taken!))))

(test "a copy of a quit event quits nothing"
  (tables:set! web:input-handlers "spin-briefly"
    (lambda (client item)
      (let ([end (+ (real-time) 500)])
        (let loop () (when (< (real-time) end) (loop))))
      (note! 'spun)))
  (let ([resender (web-test/http:page)])
    (web:set-quit-test! (client-of resender) quit-event?)
    (check-equal? 204 (web-test/http:send! resender quit-item))
    (check-equal? '(204 204)
      (web-test/http:send-numbered-all! resender (list (cons 3 '(("type" . "spin-briefly"))) (cons 2 quit-item))))
    (test-runner:wait-for-batch)
    (check-equal? '(quit-ran spun) (taken!))))

(test "each plugin has a quit test of its own for a client, an event quits when any accepts it, and taking one back leaves the other"
  (let ([other '(input-test other)] [waiting #f])
    (define (other-quit? event) (equal? "other-quit" (cdr (assoc "type" event))))
    (define (ends-with type)
      (set! waiting #f)
      (web-test/http:send! p '(("type" . "wait")))
      (web-test/http:send! p (list (cons "type" type)))
      (test-runner:wait-for-batch)
      (let ([state (task-state waiting)])
        (cancel-task waiting)
        (test-runner:wait-for-batch)
        (taken!)
        state))
    (tables:set! web:input-handlers "wait"
      (lambda (client item) (set! waiting (current-task)) (suspend (lambda (resume) (void)))))
    (tables:set! web:input-handlers "other-quit" (lambda (client item) (void)))
    (call-as-owner other (lambda () (web:set-quit-test! c other-quit?)))
    (check-equal? '(done done) (list (ends-with "keyboard-quit") (ends-with "other-quit")))
    (web:set-quit-test! c #f)
    (check-equal? '(paused done) (list (ends-with "keyboard-quit") (ends-with "other-quit")))
    (call-as-owner other (lambda () (web:set-quit-test! c (lambda (event) (car event) #f))))
    (check-equal? '(paused paused) (list (ends-with "keyboard-quit") (ends-with "other-quit")))
    (call-as-owner other (lambda () (web:set-quit-test! c #f)))))

(test "a quit test that raises is reported as its plugin's and quits nothing, and web:set-quit-test! takes a client and a procedure or #f from code that acts for an owner"
  (let ([reported (test-runner:reports-during
                    (lambda ()
                      (web:set-quit-test! c (lambda (event) (car '())))
                      (check-equal? 204 (web-test/http:send! p (noted "tested")))
                      (web:set-quit-test! c #f)
                      (test-runner:wait-for-batch))
                    1)])
    (check-equal? '(car) (map condition-who reported)))
  (check-equal? '("tested") (taken!))
  (check-raises (test-runner:raised-with 'web:set-quit-test! "not a client") (web:set-quit-test! 'nobody quit-event?))
  (check-raises (test-runner:raised-with 'web:set-quit-test! "not a procedure or #f") (web:set-quit-test! c 'quit))
  (check-raises (test-runner:raised-with 'web:set-quit-test! "this code acts for no owner")
    (call-as-owner '(tuna) (lambda () (web:set-quit-test! c quit-event?)))))

(define answer #f)

(test "each item runs as a task of its own, so one that pauses lets the next run, and Tuna is idle while it is paused"
  (tables:set! web:input-handlers "ask" (lambda (client item) (note! (suspend (lambda (resume) (set! answer resume))))))
  (check-equal? '(204 204) (web-test/http:send-all! p (list '(("type" . "ask")) (noted "typed"))))
  (check-equal? '("typed") (taken!))
  (check (real? (timers:idle-seconds)))
  (answer (lambda () "answered"))
  (test-runner:wait-for-batch)
  (check-equal? '("answered") (taken!)))

(test "while an item runs, web:current-client is its client, also after the item pauses, and #f outside an item"
  (tables:set! web:input-handlers "whose"
    (lambda (client item)
      (note! (eq? (web:current-client) client))
      (note! (eq? (suspend (lambda (resume) (set! answer resume))) (void)))
      (note! (eq? (web:current-client) client))))
  (web-test/http:send! p '(("type" . "whose")))
  (check-equal? '(#t) (taken!))
  (answer void)
  (test-runner:wait-for-batch)
  (check-equal? '(#t #t) (taken!))
  (check-equal? #f (web:current-client))
  (check-raises (lambda (e) (and (who-condition? e) (eq? 'web:current-client (condition-who e)))) (web:current-client 'nobody)))

(test "Tuna is not idle while an item runs, and is idle once none waits"
  (tables:set! web:input-handlers "idle" (lambda (client item) (note! (timers:idle-seconds))))
  (web-test/http:send! p '(("type" . "idle")))
  (check-equal? '(#f) (taken!))
  (check (real? (timers:idle-seconds))))

(test "a client holding 10,000 events behind a missing one is removed, and its page reloads"
  (let ([removed '()] [q (web-test/http:page)])
    (define (note-removed client) (set! removed (cons client removed)))
    (hooks:add! web:client-removed note-removed)
    (web-test/http:connect! q)
    (let ([client (find (lambda (c) (not (memq c removed))) (reverse (web:clients)))])
      (with-clock-held
        (lambda ()
          (check-equal? 10000 (web-test/http:send-range! q 2 10001 note))
          (check-equal? '((script "location.reload()") closed) (web-test/http:take q 2))))
      (test-runner:wait-for-batch)
      (check-equal? (list client) removed))
    (check-equal? 204 (web-test/http:send-numbered! q 1 note))
    (test-runner:wait-for-batch)
    (check-equal? '() (taken!))
    (hooks:remove! web:client-removed note-removed)))
