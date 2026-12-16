(import (tuna) (test) (test-runner) (web) (haml) (options) (tables) (timers) (web-test http))

(web-test/http:use-url! (lambda () (web:url)))
(test-runner:wait-until (lambda () (web:url)))

(options:set! web:answer-seconds 1)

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

(define (facts placed) (list (cons "type" "view") (cons "placed" placed)))

(define (answer question) (list (cons "type" "view") (cons "q" question)))

(tables:set! web:input-handlers "note" (lambda (client item) (note! (list (page-of client) (cdr (assoc "n" item))))))

(tables:set! web:input-handlers "view" (lambda (client item) (note! (list 'view (cdr (assoc "placed" item))))))

(define asked #f)

(define (ask! question) (set! asked question))

(tables:set! web:input-handlers "step"
  (lambda (client item)
    (guard (e [(cancelled? e) (note! (list 'cancelled (cancelled-reason e)))]
              [(error? e) (note! (list 'failed (condition-who e) (condition-message e)))])
      (note! (list 'answered (web:await client 'test-step ask!))))))

(define step '(("type" . "step")))

(define screens 0)

;; Each screen differs from the last, so each is sent.
(define (draw!)
  (set! screens (+ screens 1))
  (web:send-screen! c (haml (:p screens)) "Tuna")
  (car (web-test/http:next p)))

(define (confirm!) (web-test/http:confirm! p screens))

;; A page whose input was discarded has what it sends discarded until it
;; has applied a screen sent since.
(define (show-failure!)
  (draw!)
  (confirm!))

;; What a timer posts runs in a batch after the one the time moved in.
(define (advance! seconds)
  (timers:advance! seconds)
  (test-runner:wait-for-batch))

(timers:hold-clock!)

(test "a command that awaits an answer of its page gets it as it arrives, ahead of its turn, while the page's later inputs wait for the command, and another page's inputs and a timer run"
  (let ([ignored (web:ignored-answers)])
    (check-equal? 204 (web-test/http:send! p step))
    (check-equal? 204 (web-test/http:send! p note))
    (check-equal? 204 (web-test/http:send! q note))
    (timers:run-after 0.5 (lambda () (note! 'timer)))
    (advance! 0.6)
    (check-equal? '((q 1) timer) (taken!))
    (check-equal? '(204) (web-test/http:send-posts! p (list (list 'report 2 2 (answer (+ asked 1))))))
    (test-runner:wait-for-batch)
    (check-equal? '() (taken!))
    (check-equal? '(204) (web-test/http:send-posts! p (list (list 'report 3 2 (answer asked)))))
    (test-runner:wait-for-batch)
    (check-equal? `((answered (("type" . "view") ("q" . ,asked) ("r" . 3))) (p 2)) (taken!))
    (check-equal? ignored (web:ignored-answers))))

(test "an answer runs no handler and is passed over at its turn, a copy of it is dropped, and an answer to a question no command waits on runs nothing and is counted"
  (let ([ignored (web:ignored-answers)])
    (check-equal? '(204 204 204)
      (web-test/http:send-posts! p (list (list 'report 1 2 (facts 8)) (list 'report 3 2 (answer asked)) (list 'report 4 2 (facts 9)))))
    (test-runner:wait-for-batch)
    (check-equal? '((view 8) (view 9)) (taken!))
    (check-equal? (+ ignored 2) (web:ignored-answers))
    (check-equal? 204 (web-test/http:send! p note))
    (check-equal? '((p 3)) (taken!))))

(test "an answer that comes after its number was passed over goes to the command all the same, and is counted late"
  (let ([late (web:late-events)])
    (web-test/http:send! p step)
    (check-equal? '(204 204) (web-test/http:send-posts! p (list (list 'input 5 5 note) (list 'input 6 5 note))))
    (advance! 0.11)
    (check-equal? '() (taken!))
    (check-equal? late (web:late-events))
    (check-equal? '(204) (web-test/http:send-posts! p (list (list 'report 5 4 (answer asked)))))
    (test-runner:wait-for-batch)
    (check-equal? `((answered (("type" . "view") ("q" . ,asked) ("r" . 5))) (p 5) (p 6)) (taken!))
    (check-equal? (+ late 1) (web:late-events))))

(test "a report that names no question is no answer: its handler runs while the command waits, ahead of the inputs held behind the command"
  (web-test/http:send! p step)
  (web-test/http:send! p note)
  (check-equal? '(204 204) (web-test/http:send-posts! p (list (list 'report 6 8 (facts 4)) (list 'report 7 8 (facts 5)))))
  (test-runner:wait-for-batch)
  (check-equal? '((view 4) (view 5)) (taken!))
  (check-equal? '(204) (web-test/http:send-posts! p (list (list 'report 8 8 (answer asked)))))
  (test-runner:wait-for-batch)
  (check-equal? '(answered (p 8)) (let ([ran (taken!)]) (list (caar ran) (cadr ran)))))

(test "a command may ask one question after another, each with the next number, and the answer to the first resumes nothing once it is answered"
  (let ([questions '()] [ignored (web:ignored-answers)])
    (tables:set! web:input-handlers "twice"
      (lambda (client item)
        (let* ([ask! (lambda (question) (set! questions (cons question questions)))]
               [first (web:await client 'twice ask!)]
               [second (web:await client 'twice ask!)])
          (note! (list (cdr (assoc "q" first)) (cdr (assoc "q" second)))))))
    (web-test/http:send! p '(("type" . "twice")))
    (web-test/http:send! p note)
    (test-runner:wait-for-batch)
    (check-equal? 1 (length questions))
    (web-test/http:send-report! p (answer (car questions)))
    (test-runner:wait-for-batch)
    (check-equal? (list (+ (cadr questions) 1) (cadr questions)) questions)
    (web-test/http:send-report! p (answer (cadr questions)))
    (test-runner:wait-for-batch)
    (check-equal? '() (taken!))
    (check-equal? (+ ignored 1) (web:ignored-answers))
    (web-test/http:send-report! p (answer (car questions)))
    (test-runner:wait-for-batch)
    (check-equal? (list (reverse questions) '(p 10)) (taken!))))

(test "the wait ends a second after the screen drawn since it began went to the page: the command fails with an error that names it and says how many inputs were not run, none of them runs, and a late answer resumes nothing"
  (let ([ignored (web:ignored-answers)])
    (web-test/http:send! p step)
    (web-test/http:send! p note)
    (web-test/http:send! p note)
    (advance! 5)
    (check-equal? '() (taken!))
    (check-equal? 'screen (draw!))
    (advance! 0.9)
    (check-equal? '() (taken!))
    (advance! 0.2)
    (check-equal? '((failed test-step "its page did not answer in 1 s, so 2 inputs typed after it were not run")) (taken!))
    (confirm!)
    (web-test/http:send-report! p (answer asked))
    (test-runner:wait-for-batch)
    (check-equal? '() (taken!))
    (check-equal? (+ ignored 1) (web:ignored-answers))))

(test "an input the page sent before it applied a screen sent since the failure is not run either, and the first sent after says how many were not"
  (check-equal? 204 (web-test/http:send! p note))
  (test-runner:wait-for-batch)
  (check-equal? '() (taken!))
  (show-failure!)
  (check-equal? '((web "~a more ~a typed before that showed ~a not run" 1 "input" "was"))
    (map (lambda (r) (cons* (condition-who r) (condition-message r) (condition-irritants r)))
         (test-runner:reports-during (lambda () (web-test/http:send! p note)) 1)))
  (check-equal? '((p 15)) (taken!)))

(test "a command that fails with no input behind it says only that its page did not answer, and the failure is reported as the command's error"
  (tables:set! web:input-handlers "bare-step" (lambda (client item) (web:await client 'bare-step ask!)))
  (web-test/http:send! p '(("type" . "bare-step")))
  (check-equal? 'screen (draw!))
  (check-equal? '((bare-step "its page did not answer in 1 s"))
    (map (lambda (r) (list (condition-who r) (condition-message r)))
         (test-runner:reports-during (lambda () (advance! 1.1)) 1)))
  (confirm!)
  (show-failure!))

(test "a screen that waits behind one in flight starts the limit when it goes"
  (check-equal? 'screen (draw!))
  (web-test/http:send! p step)
  (set! screens (+ screens 1))
  (web:send-screen! c (haml (:p screens)) "Tuna")
  (advance! 0.9)
  (check-equal? '() (taken!))
  (web-test/http:confirm! p (- screens 1))
  (check-equal? 'screen (car (web-test/http:next p)))
  (advance! 0.9)
  (check-equal? '() (taken!))
  (advance! 0.2)
  (check-equal? '((failed test-step "its page did not answer in 1 s")) (taken!))
  (confirm!)
  (show-failure!))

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
  (tables:set! web:input-handlers "two-steps"
    (lambda (client item)
      (web:await client 'two-steps ask!)
      (guard (e [(error? e) (note! (list 'failed (condition-who e) (condition-message e)))])
        (web:await client 'two-steps ask!))))
  (web-test/http:send! p '(("type" . "two-steps")))
  (check-equal? 'screen (draw!))
  (confirm!)
  (web-test/http:send-report! p (answer asked))
  (test-runner:wait-for-batch)
  (web:send-screen! c (haml (:p screens)) "Tuna")
  (check-equal? 'timeout (web-test/http:next p 0.2))
  (advance! 1.1)
  (check-equal? '((failed two-steps "its page did not answer in 1 s")) (taken!))
  (show-failure!))

(test "an answer that comes within the limit ends it: no later end reaches the page's next wait"
  (web-test/http:send! p step)
  (check-equal? 'screen (draw!))
  (advance! 0.5)
  (web-test/http:send-report! p (answer asked))
  (test-runner:wait-for-batch)
  (check-equal? 'answered (caar (taken!)))
  (web-test/http:send! p step)
  (advance! 0.7)
  (check-equal? '() (taken!))
  (web-test/http:send-report! p (answer asked))
  (test-runner:wait-for-batch)
  (check-equal? 'answered (caar (taken!)))
  (confirm!))

(test "a screen says the page's input is held while its command waits, and a screen that says it no longer is goes though nothing else changed"
  (web-test/http:send! p step)
  (check-equal? 'screen (draw!))
  (check-equal? #t (web-test/http:held? p))
  (confirm!)
  (web-test/http:send-report! p (answer asked))
  (test-runner:wait-for-batch)
  (check-equal? 'answered (caar (taken!)))
  (web:send-screen! c (haml (:p screens)) "Tuna")
  (set! screens (+ screens 1))
  (check-equal? (list 'screen screens) (list-head (web-test/http:next p) 2))
  (check-equal? #f (web-test/http:held? p))
  (confirm!))

(test "a command that cannot use its answer refuses it: the inputs held behind it are not run and its error says how many; only the command just answered may refuse, and only before the page's next input runs"
  (tables:set! web:input-handlers "refuse"
    (lambda (client item)
      (guard (e [(error? e) (note! (list 'failed (condition-who e) (condition-message e)))])
        (web:await client 'refuser ask!)
        (web:refuse-answer client 'refuser "the view changed while its page answered"))))
  (web-test/http:send! p '(("type" . "refuse")))
  (web-test/http:send! p note)
  (web-test/http:send-report! p (answer asked))
  (test-runner:wait-for-batch)
  (check-equal? '((failed refuser "the view changed while its page answered, so 1 input typed after it was not run")) (taken!))
  (show-failure!)
  (check-raises (test-runner:raised-with 'web:refuse-answer "the calling command was not just given an answer by the client")
    (web:refuse-answer c 'nobody "no"))
  (let ([late #f])
    (tables:set! web:input-handlers "late-refuse"
      (lambda (client item)
        (web:await client 'refuser ask!)
        (set! late (current-task))
        (suspend (lambda (resume) (void)))))
    (web-test/http:send! p '(("type" . "late-refuse")))
    (web-test/http:send-report! p (answer asked))
    (web-test/http:send! p note)
    (test-runner:wait-until (lambda () late))
    (test-runner:wait-for-batch)
    (check-equal? 1 (length (taken!)))
    (check-raises (test-runner:raised-with 'web:refuse-answer "the calling command was not just given an answer by the client")
      (web:refuse-answer c 'refuser "no"))
    (stop-task late)
    (test-runner:wait-until (lambda () (eq? 'done (task-state late))))))

(test "an input the page's quit test accepts cancels the waiting command: the input held behind it is not run and is counted, and the quit and the input after it run"
  (tables:set! web:input-handlers "quit" (lambda (client item) (note! 'quit-ran)))
  (web:set-quit-test! c (lambda (event) (equal? "quit" (cdr (assoc "type" event)))))
  (web-test/http:send! p step)
  (check-equal? '((test-step "a quit ended it, so 1 input typed after it was not run"))
    (map (lambda (r) (list (condition-who r) (condition-message r)))
         (test-runner:reports-during
           (lambda () (check-equal? '(204 204 204) (web-test/http:send-all! p (list note '(("type" . "quit")) note))))
           1)))
  (test-runner:wait-for-batch)
  (let ([ran (taken!)])
    (check-equal? '((cancelled quit) quit-ran p) (list (car ran) (cadr ran) (car (caddr ran))))
    (check-equal? 3 (length ran)))
  (web:set-quit-test! c #f)
  (web-test/http:send! p step)
  (web-test/http:send-report! p (answer asked))
  (test-runner:wait-for-batch)
  (check-equal? 'answered (caar (taken!))))

(define (join t) (call-with-values (lambda () (join-task t)) list))

;; A raise that left a task would be reported, so the task returns it.
(define (failing-wait client who)
  (spawn-task
    (lambda (restore)
      (guard (e [(error? e) (list 'failed (condition-who e) (condition-message e))])
        (web:await client who ask!)))))

(define (ended t) (caadr (join t)))

(test "a page owes one answer at a time: a second wait raises, and leaves the first"
  (let ([first (spawn-task (lambda (restore) (web:await c 'first ask!)))])
    (test-runner:wait-for-batch)
    (let ([question asked])
      (check-raises (test-runner:raised-with 'web:await "the client already awaits an answer")
        (web:await c 'second ask!))
      (check-equal? question asked)
      (check-equal? 'paused (task-state first))
      (web-test/http:send-report! p (answer question))
      (check-equal? `(returned (("type" . "view") ("q" . ,question))) (let ([ended (join first)]) (list (car ended) (list-head (caadr ended) 2)))))))

(test "a command stopped while it waits holds its page's inputs no longer, and the page may be asked again"
  (let ([waiter (spawn-task (lambda (restore) (web:await c 'waiter ask!)))])
    (test-runner:wait-for-batch)
    (web-test/http:send! p note)
    (check-equal? '() (taken!))
    (stop-task waiter)
    (test-runner:wait-until (lambda () (eq? 'done (task-state waiter))))
    (test-runner:wait-for-batch)
    (check-equal? 1 (length (taken!)))
    (let ([again (spawn-task (lambda (restore) (web:await c 'again ask!)))])
      (test-runner:wait-for-batch)
      (web-test/http:send-report! p (answer asked))
      (check-equal? 'returned (car (join again))))))

(test "a page whose stream has closed is waited for as long as any other, and its command fails at the limit unless the stream opens again and the page answers"
  (web-test/http:close! q)
  (let ([d (cadr (web:clients))] [n 0])
    ;; Tuna learns that a stream has closed when it next writes to it, and
    ;; it writes a title it has not sent at once.
    (test-runner:wait-until
      (lambda ()
        (set! n (+ n 1))
        (web:send-screen! d (haml (:p "closed")) (format "Closed? ~a" n))
        (fx= 1 (length (web:clients)))))
    (let ([waiter (failing-wait d 'closed)])
      (test-runner:wait-for-batch)
      (advance! 0.9)
      (check-equal? 'paused (task-state waiter))
      (advance! 0.2)
      (check-equal? '(failed closed "its page did not answer in 1 s") (ended waiter)))
    (let ([waiter (spawn-task (lambda (restore) (web:await d 'reopened ask!)))])
      (test-runner:wait-for-batch)
      (advance! 0.5)
      (web-test/http:connect! q)
      (web-test/http:send-report! q (answer asked))
      (check-equal? 'returned (car (join waiter))))))

(test "a command that waits on a page that goes, or asks one that has gone, fails with an error that says so"
  (let ([waiter (failing-wait c 'waiter)])
    (test-runner:wait-for-batch)
    (check-equal? 204 (web-test/http:goodbye! p))
    (check-equal? '(failed waiter "its page has gone") (ended waiter))
    (check-equal? '(failed asker "its page has gone") (ended (failing-wait c 'asker)))))

(timers:release-clock!)

;; A code page's item is handed over as posted, with no number added.
(define numbered-note '(("type" . "note") ("n" . 0)))

(define (open-code-page)
  (web:open-client (lambda (client screen title) (void)) (lambda (client call value) (void)) (lambda (client question value) 'null)))

(test "a code page's answer is posted as a report, which is given its number, past the inputs posted before it, and the limit runs from the next screen the page is given"
  (let* ([page (open-code-page)]
         [waiter (spawn-task (lambda (restore) (web:await page 'coded ask!)))])
    (test-runner:wait-for-batch)
    (web:post-input! page numbered-note)
    (web:post-report! page (facts 3))
    (test-runner:wait-for-batch)
    (check-equal? '((view 3)) (taken!))
    (web:post-report! page (answer asked))
    (check-equal? `(returned ((("type" . "view") ("q" . ,asked) ("r" . 2)))) (join waiter))
    (test-runner:wait-for-batch)
    (check-equal? 1 (length (taken!)))
    (let ([failing (failing-wait page 'coded)])
      (timers:hold-clock!)
      (test-runner:wait-for-batch)
      (web:post-input! page numbered-note)
      (advance! 5)
      (check-equal? 'paused (task-state failing))
      (web:send-screen! page (haml (:p "step")) "Tuna")
      (advance! 1.1)
      (timers:release-clock!)
      (check-equal? '(failed coded "its page did not answer in 1 s, so 1 input typed after it was not run") (ended failing))
      (web:post-input! page numbered-note)
      (test-runner:wait-for-batch)
      (check-equal? 1 (length (taken!))))
    (web:close-client! page)))

(test "a code page's input posted after its answer and before the command resumes is not run when the command refuses the answer"
  (let* ([page (open-code-page)]
         [refuser (spawn-task
                    (lambda (restore)
                      (guard (e [(error? e) (condition-message e)])
                        (web:await page 'coded ask!)
                        (web:refuse-answer page 'coded "no fit"))))])
    (test-runner:wait-for-batch)
    (web:post-report! page (answer asked))
    (web:post-input! page numbered-note)
    (check-equal? '(returned ("no fit, so 1 input typed after it was not run")) (join refuser))
    (test-runner:wait-for-batch)
    (check-equal? '() (taken!))
    (web:post-input! page numbered-note)
    (test-runner:wait-for-batch)
    (check-equal? 1 (length (taken!)))
    (web:close-client! page)))

(test "web:await takes a client, a name and a procedure, web:refuse-answer a client, a name and a string, and web:post-report! an item whose q, if it has one, is a question's number"
  (let ([page (open-code-page)])
    (check-raises (test-runner:raised-with 'web:await "not a client") (web:await 'nobody 'who ask!))
    (check-raises (test-runner:raised-with 'web:await "not a name") (web:await page "who" ask!))
    (check-raises (test-runner:raised-with 'web:await "not a procedure") (web:await page 'who 1))
    (check-raises (test-runner:raised-with 'web:refuse-answer "not a client") (web:refuse-answer 'nobody 'who "why"))
    (check-raises (test-runner:raised-with 'web:refuse-answer "not a name") (web:refuse-answer page "who" "why"))
    (check-raises (test-runner:raised-with 'web:refuse-answer "not a string") (web:refuse-answer page 'who 'why))
    (check-raises (test-runner:raised-with 'web:post-report! "not a client web:open-client opened") (web:post-report! c note))
    (check-raises (test-runner:raised-with 'web:post-report! "not an item") (web:post-report! page '((type . "x"))))
    (check-raises (test-runner:raised-with 'web:post-report! "not a question's number") (web:post-report! page '(("type" . "x") ("q" . 0))))
    (web:close-client! page)
    (check-raises (test-runner:raised-with 'web:post-report! "a closed client") (web:post-report! page note))))
