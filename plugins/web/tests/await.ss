(import (tuna) (test) (test-runner) (web) (haml) (tables) (timers) (web-test http))

(web-test/http:use-url! (lambda () (web:url)))
(test-runner:wait-until (lambda () (web:url)))

(define log '())
(define (note! x) (set! log (cons x log)))
(define (taken!) (let ([l (reverse log)]) (set! log '()) l))

(define p (web-test/http:page))
(web-test/http:connect! p)
(define c (car (web:clients)))

(define q (web-test/http:page))
(web-test/http:connect! q)

(define (page-of client) (if (eq? client c) 'p 'q))

(define note '(("type" . "note")))

(define (placed n) (list (cons "type" "view") (cons "placed" n)))

(tables:set! web:input-handlers "note" (lambda (client item) (note! (list (page-of client) (cdr (assoc "n" item))))))

(tables:set! web:input-handlers "view" (lambda (client item) (note! (list 'view (cdr (assoc "placed" item))))))

(tables:set! web:input-handlers "probe" (lambda (client item) (note! 'probe)))

(tables:set! web:input-handlers "step"
  (lambda (client item)
    (guard (e [(cancelled? e) (note! (list 'cancelled (cancelled-reason e)))])
      (note! (list 'awaited (web:await client "view" "placed" (cdr (assoc "to" item))))))))

(define (step to) (list (cons "type" "step") (cons "to" to)))

(define screens 0)

;; Each screen differs from the last, so each is sent.
(define (draw!)
  (set! screens (+ screens 1))
  (web:send-screen! c (haml (:p screens)) "Tuna")
  (car (web-test/http:next p)))

(define (confirm!) (web-test/http:confirm! p screens))

;; What a timer posts runs in a batch after the one the time moved in.
(define (advance! seconds)
  (timers:advance! seconds)
  (test-runner:wait-for-batch))

(timers:hold-clock!)

(test "a command that awaits an event of its page gets it as it arrives, ahead of its number, while the page's later events wait for the command and another page's run"
  (check-equal? 204 (web-test/http:send! p (step 9)))
  (check-equal? 204 (web-test/http:send! p note))
  (check-equal? 204 (web-test/http:send! q note))
  (check-equal? '((q 1)) (taken!))
  (check-equal? 204 (web-test/http:send-numbered! p 5 (placed 8)))
  (check-equal? '() (taken!))
  (check-equal? 204 (web-test/http:send-numbered! p 6 (placed 9)))
  (test-runner:wait-for-batch)
  (check-equal? '((awaited (("type" . "view") ("placed" . 9) ("n" . 6))) (p 2)) (taken!)))

(test "an awaited event runs no handler, is passed over at its turn, and a copy of it is dropped"
  (check-equal? '(204 204 204) (web-test/http:send-numbered-all! p (list (cons 4 note) (cons 6 (placed 9)) (cons 3 note))))
  (check-equal? '((p 3) (p 4) (view 8)) (taken!))
  (check-equal? 204 (web-test/http:send! p note))
  (check-equal? '((p 7)) (taken!)))

(test "an awaited event that comes after its number was passed over goes to the command all the same, and is counted late"
  (let ([late (web:late-events)])
    (web-test/http:send! p (step 10))
    (check-equal? 204 (web-test/http:send-numbered! p 10 note))
    (check-equal? 204 (web-test/http:send-numbered! p 11 note))
    (advance! 0.11)
    (check-equal? '() (taken!))
    (check-equal? late (web:late-events))
    (check-equal? 204 (web-test/http:send-numbered! p 9 (placed 10)))
    (test-runner:wait-for-batch)
    (check-equal? '((awaited (("type" . "view") ("placed" . 10) ("n" . 9))) (p 10) (p 11)) (taken!))
    (check-equal? (+ late 1) (web:late-events))))

(test "an event of the awaited type whose field differs, or of another type with the field, is not the one awaited"
  (web-test/http:send! p (step 3))
  (check-equal? '(204 204) (web-test/http:send-all! p (list (placed 4) '(("type" . "probe") ("placed" . 3)))))
  (test-runner:wait-for-batch)
  (check-equal? '() (taken!))
  (web-test/http:send! p (placed 3))
  (test-runner:wait-for-batch)
  (let ([ran (taken!)])
    (check-equal? '(awaited (view 4) probe) (cons (caar ran) (cdr ran)))))

(test "an event without the awaited field is not the one awaited, even when #f is awaited"
  (let ([waiter (spawn-task (lambda (restore) (web:await c "view" "rest" #f)))])
    (test-runner:wait-for-batch)
    (web-test/http:send! p (placed 1))
    (test-runner:wait-for-batch)
    (check-equal? 'paused (task-state waiter))
    (web-test/http:send! p '(("type" . "view") ("placed" . 2) ("rest" . #f)))
    (check-equal? '(returned ("view" 2 #f))
      (let-values ([(how values) (join-task waiter)])
        (list how (map (lambda (name) (cdr (assoc name (car values)))) '("type" "placed" "rest")))))
    (test-runner:wait-for-batch)
    (check-equal? '((view 1)) (taken!))))

(test "the wait lapses a second after the screen drawn since it began went to the page: the command gets #f, the held events run, and the lapse is counted"
  (let ([lapsed (web:lapsed-waits)])
    (web-test/http:send! p (step 1))
    (web-test/http:send! p note)
    (advance! 5)
    (check-equal? '() (taken!))
    (check-equal? 'screen (draw!))
    (advance! 0.9)
    (check-equal? '() (taken!))
    (advance! 0.2)
    (check-equal? '(awaited #f) (car (taken!)))
    (check-equal? (+ lapsed 1) (web:lapsed-waits))
    (confirm!)))

(test "a screen that waits behind one in flight starts the limit when it goes"
  (check-equal? 'screen (draw!))
  (web-test/http:send! p (step 2))
  (set! screens (+ screens 1))
  (web:send-screen! c (haml (:p screens)) "Tuna")
  (advance! 0.9)
  (check-equal? '() (taken!))
  (web-test/http:confirm! p (- screens 1))
  (check-equal? 'screen (car (web-test/http:next p)))
  (advance! 0.9)
  (check-equal? '() (taken!))
  (advance! 0.2)
  (check-equal? '((awaited #f)) (taken!))
  (confirm!))

(test "a screen waiting behind one in flight that the page never confirms goes when the second since that one was sent has passed"
  (check-equal? 'screen (draw!))
  (set! screens (+ screens 1))
  (web:send-screen! c (haml (:p screens)) "Tuna")
  (advance! 0.9)
  (check-equal? 'timeout (web-test/http:next p 0.2))
  (advance! 0.2)
  (check-equal? (list 'screen screens) (list-head (web-test/http:next p) 2))
  (confirm!))

(test "a client given a screen that sends nothing has all it will get, so the limit starts then"
  (web-test/http:send! p (step 3))
  (web:send-screen! c (haml (:p screens)) "Tuna")
  (advance! 1.1)
  (check-equal? '((awaited #f)) (taken!)))

(test "an answer that comes within the limit ends it: no later lapse reaches the page's next wait"
  (let ([lapsed (web:lapsed-waits)])
    (web-test/http:send! p (step 4))
    (check-equal? 'screen (draw!))
    (advance! 0.5)
    (web-test/http:send! p (placed 4))
    (test-runner:wait-for-batch)
    (check-equal? 'awaited (caar (taken!)))
    (web-test/http:send! p (step 5))
    (advance! 0.7)
    (check-equal? '() (taken!))
    (web-test/http:send! p (placed 5))
    (test-runner:wait-for-batch)
    (check-equal? 'awaited (caar (taken!)))
    (check-equal? lapsed (web:lapsed-waits))
    (confirm!)))

(test "an event the page's quit test accepts cancels the waiting command, and the events held behind it then run in order, the quit among them"
  (tables:set! web:input-handlers "quit" (lambda (client item) (note! 'quit-ran)))
  (web:set-quit-test! c (lambda (event) (equal? "quit" (cdr (assoc "type" event)))))
  (web-test/http:send! p (step 6))
  (check-equal? '(204 204 204) (web-test/http:send-all! p (list note '(("type" . "quit")) note)))
  (test-runner:wait-for-batch)
  (let ([ran (taken!)])
    (check-equal? '((cancelled quit) p quit-ran p) (list (car ran) (car (cadr ran)) (caddr ran) (car (cadddr ran)))))
  (web:set-quit-test! c #f)
  (web-test/http:send! p (step 7))
  (web-test/http:send! p (placed 7))
  (test-runner:wait-for-batch)
  (check-equal? 'awaited (caar (taken!))))

(define (join t) (call-with-values (lambda () (join-task t)) list))

(test "a page owes one event at a time: a second wait raises, and leaves the first"
  (let ([first (spawn-task (lambda (restore) (web:await c "view" "placed" 20)))])
    (test-runner:wait-for-batch)
    (check-raises (test-runner:raised-with 'web:await "the client already awaits an event")
      (web:await c "view" "placed" 21))
    (check-equal? 'paused (task-state first))
    (web-test/http:send! p (placed 20))
    (check-equal? '(returned (("type" . "view") ("placed" . 20))) (let ([ended (join first)]) (list (car ended) (list-head (caadr ended) 2))))))

(test "a command stopped while it waits holds its page's events no longer, and the page may be awaited again"
  (let ([waiter (spawn-task (lambda (restore) (web:await c "view" "placed" 30)))])
    (test-runner:wait-for-batch)
    (web-test/http:send! p note)
    (check-equal? '() (taken!))
    (stop-task waiter)
    (test-runner:wait-until (lambda () (eq? 'done (task-state waiter))))
    (test-runner:wait-for-batch)
    (check-equal? 1 (length (taken!)))
    (let ([again (spawn-task (lambda (restore) (web:await c "view" "placed" 31)))])
      (test-runner:wait-for-batch)
      (web-test/http:send! p (placed 31))
      (check-equal? 'returned (car (join again))))))

(test "a wait on a page whose stream has closed, or that has gone, gets #f, as does one whose page goes meanwhile"
  (let ([waiter (spawn-task (lambda (restore) (web:await c "view" "placed" 40)))])
    (test-runner:wait-for-batch)
    (check-equal? 204 (web-test/http:goodbye! p))
    (check-equal? '(returned (#f)) (join waiter))
    (check-equal? #f (web:await c "view" "placed" 41)))
  (let ([d (car (web:clients))])
    (web-test/http:close! q)
    ;; Tuna learns that a stream has closed when it next writes to it, and
    ;; it writes a title it has not sent at once.
    (let ([n 0])
      (test-runner:wait-until
        (lambda ()
          (set! n (+ n 1))
          (web:send-screen! d (haml (:p "closed")) (format "Closed? ~a" n))
          (null? (web:clients)))))
    (check-equal? #f (web:await d "view" "placed" 42))))

(timers:release-clock!)

(define (open-code-page)
  (web:open-client (lambda (client screen title) (void)) (lambda (client call value) (void)) (lambda (client question value) 'null)))

(test "a code page's awaited event is posted as its other input, and the limit runs from the next screen it is given"
  (let* ([page (open-code-page)]
         [waiter (spawn-task (lambda (restore) (web:await page "view" "placed" 1)))])
    (test-runner:wait-for-batch)
    (web:post-input! page '(("type" . "probe")))
    (test-runner:wait-for-batch)
    (check-equal? '() (taken!))
    (web:post-input! page (placed 1))
    (check-equal? '(returned ((("type" . "view") ("placed" . 1)))) (join waiter))
    (test-runner:wait-for-batch)
    (check-equal? '(probe) (taken!))
    (let ([lapsing (spawn-task (lambda (restore) (web:await page "view" "placed" 2)))])
      (timers:hold-clock!)
      (test-runner:wait-for-batch)
      (advance! 5)
      (check-equal? 'paused (task-state lapsing))
      (web:send-screen! page (haml (:p "step")) "Tuna")
      (advance! 1.1)
      (timers:release-clock!)
      (check-equal? '(returned (#f)) (join lapsing)))
    (web:close-client! page)))

(test "web:await takes a client, a type and a field's name"
  (check-raises (test-runner:raised-with 'web:await "not a client") (web:await 'nobody "view" "placed" 1))
  (check-raises (test-runner:raised-with 'web:await "not an event's type") (web:await c 'view "placed" 1))
  (check-raises (test-runner:raised-with 'web:await "not a field's name") (web:await c "view" 'placed 1)))
