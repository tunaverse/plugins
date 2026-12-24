#!tuna
(import (tuna) (test) (test-runner) (web) (haml) (tables) (web-test http))

(web-test/http:use-url! (lambda () (web:url)))
(test-runner:wait-until (lambda () (web:url)))

(define log '())
(define (note! x) (set! log (cons x log)))
(define (taken!) (let ([l (reverse log)]) (set! log '()) l))

(define p (web-test/http:page))
(web-test/http:connect! p)
(define c (car (web:clients)))

(define asked #f)
(define (ask! q) (set! asked q))

(define reader #f)

(tables:set! web:input-handlers "number"
  (lambda (client item)
    (note! (list 'number (web:input-number)))
    (note! (list 'resumed (web:suspend-for-input (lambda (resume) (set! reader resume))) (web:input-number)))))

(tables:set! web:input-handlers "field"
  (lambda (client item)
    (note! (list 'field (web:input-field client "n") (web:input-field client "absent")))))

(tables:set! web:input-handlers "note"
  (lambda (client item)
    (let ([n (cdr (assoc "n" item))])
      (if reader
          (let ([resume reader]) (set! reader #f) (resume (lambda () n)))
          (note! (list 'note n))))))

(tables:set! web:input-handlers "step"
  (lambda (client item)
    (web:await client 'step ask!)
    (note! 'answered)))

(tables:set! web:input-handlers "read"
  (lambda (client item)
    (note! (list 'read (web:suspend-for-input (lambda (resume) (set! reader resume)))))))

(tables:set! web:input-handlers "refuse"
  (lambda (client item)
    (guard (e [(error? e) (note! (list 'refused (condition-who e) (condition-message e)))])
      (web:refuse-input 'refuser "it did not fit"))))

(define applied 0)
(define reports 0)
(define inputs 0)

;; Posted in the main thread's own time, so the test chooses what is
;; queued when each arrives.
(define (post! type)
  (set! inputs (+ inputs 1))
  (web-test/http:status
    (web-test/http:post-in-batch "/input" '(("content-type" . "application/json"))
      (format "{\"client\": ~s, \"applied\": ~a, \"event\": {\"type\": ~s, \"n\": ~a}, \"after\": ~a}"
        (web-test/http:id p) applied type inputs reports))))

(define (answer!)
  (set! reports (+ reports 1))
  (web-test/http:status
    (web-test/http:post-in-batch "/input" '(("content-type" . "application/json"))
      (format "{\"client\": ~s, \"applied\": ~a, \"report\": {\"type\": \"view\", \"r\": ~a, \"q\": ~a}, \"after\": ~a}"
        (web-test/http:id p) applied reports asked inputs))))

(define screens 0)

;; Every screen draws the same content, so one comes only when it tells
;; something new of the inputs.
(define (screen)
  (web:send-screen! c (haml (:p "same")) "Tuna")
  (let ([e (web-test/http:next p 1)])
    (and (pair? e)
         (begin
           (set! screens (cadr e))
           (set! applied screens)
           (web-test/http:confirm! p screens)
           (web-test/http:outcomes p)))))

(test "a screen tells that inputs whose handlers returned are applied, though nothing else on it changed, and none comes when nothing did"
  (check-equal? '(0 ()) (screen))
  (check-equal? #f (screen))
  (check-equal? 204 (post! "note"))
  (check-equal? 204 (post! "note"))
  (test-runner:wait-for-batch)
  (check-equal? '((note 1) (note 2)) (taken!))
  (check-equal? '(2 ()) (screen)))

(test "an input whose command waits for its page has not ended, nor have those held behind it, until the command ends"
  (check-equal? 204 (post! "step"))
  (check-equal? 204 (post! "note"))
  (test-runner:wait-for-batch)
  (check-equal? #f (screen))
  (check-equal? 204 (answer!))
  (test-runner:wait-for-batch)
  (check-equal? '(answered (note 4)) (taken!))
  (check-equal? '(4 ()) (screen)))

(test "an input whose handler becomes a reader is applied as it pauses, before its command ends"
  (check-equal? 204 (post! "read"))
  (test-runner:wait-for-batch)
  (check-equal? '() (taken!))
  (check-equal? '(5 ()) (screen))
  (check-equal? 204 (post! "note"))
  (test-runner:wait-for-batch)
  (check-equal? '((read 6)) (taken!))
  (check-equal? '(6 ()) (screen)))

(test "web:refuse-input refuses the input its handler runs for and discards those sent after it, and its error says how many; the page is told both and later screens go on telling them"
  (check-equal? 204 (post! "refuse"))
  (check-equal? 204 (post! "note"))
  (check-equal? 204 (post! "note"))
  (test-runner:wait-for-batch)
  (check-equal? '((refused refuser "it did not fit, so 2 inputs typed after it were not run")) (taken!))
  (check-equal? '(9 ((7 7 refused) (8 9 discarded))) (screen))
  (check-equal? 204 (post! "note"))
  (test-runner:wait-for-batch)
  (check-equal? '((note 10)) (taken!))
  (check-equal? '(10 ((7 7 refused) (8 9 discarded))) (screen)))

(test "an input sent before the page applied the screen after a refusal is discarded"
  (check-equal? 204 (post! "refuse"))
  (test-runner:wait-for-batch)
  (taken!)
  (check-equal? '(11 ((7 7 refused) (8 9 discarded) (11 11 refused))) (screen))
  (set! applied (- applied 1))
  (check-equal? 204 (post! "note"))
  (test-runner:wait-for-batch)
  (check-equal? '() (taken!))
  (set! applied screens)
  (check-equal? '((1 "input" "was"))
    (map condition-irritants (test-runner:reports-during (lambda () (post! "note") (test-runner:wait-for-batch)) 1)))
  (check-equal? '((note 13)) (taken!))
  (check-equal? '(13 ((7 7 refused) (8 9 discarded) (11 11 refused) (12 12 discarded))) (screen)))

(test "the refused and discarded are told for the 64 inputs up to the last ended, and no further back"
  (let loop ([k 0]) (when (< k 59) (post! "note") (loop (+ k 1))))
  (test-runner:wait-for-batch)
  (taken!)
  (check-equal? '(72 ((9 9 discarded) (11 11 refused) (12 12 discarded))) (screen))
  (post! "note")
  (test-runner:wait-for-batch)
  (taken!)
  (check-equal? '(73 ((11 11 refused) (12 12 discarded))) (screen))
  (post! "note")
  (post! "note")
  (test-runner:wait-for-batch)
  (taken!)
  (check-equal? '(75 ((12 12 discarded))) (screen)))

(test "web:refuse-input refuses to run where no page's input is handled"
  (check-equal? #t (guard (e [(assertion-violation? e) #t]) (web:refuse-input 'nobody "why") #f))
  (check-equal? #t (guard (e [(assertion-violation? e) #t]) (web:refuse-input "nobody" "why") #f)))

(test "web:input-number is the number of the input whose handler runs, and #f where none does, as in a command a later input resumed"
  (check-equal? #f (web:input-number))
  (check-equal? 204 (post! "number"))
  (test-runner:wait-for-batch)
  (check-equal? '((number 76)) (taken!))
  (check-equal? 204 (post! "note"))
  (test-runner:wait-for-batch)
  (check-equal? '((resumed 77 #f)) (taken!)))

(test "web:input-field is a field of the client's newest input whose handler has started: its own while it runs, still that one after it ends, and not one held behind a waiting command"
  (check-equal? 204 (post! "field"))
  (test-runner:wait-for-batch)
  (check-equal? '((field 78 #f)) (taken!))
  (check-equal? 78 (web:input-field c "n"))
  (check-equal? 204 (post! "step"))
  (check-equal? 204 (post! "note"))
  (test-runner:wait-for-batch)
  (check-equal? 79 (web:input-field c "n"))
  (check-equal? 204 (answer!))
  (test-runner:wait-for-batch)
  (check-equal? '(answered (note 80)) (taken!))
  (check-equal? 80 (web:input-field c "n"))
  (check-equal? #t (guard (e [(assertion-violation? e) #t]) (web:input-field 'nobody "n") #f)))

(test "a screen that waited behind another tells what had become of the inputs when it was drawn, not of one that ended as it waited; the next draw tells of that one, though it draws the same"
  (web:send-screen! c (haml (:p "sent at once")) "Tuna")
  (let* ([sent (cadr (web-test/http:next p 1))] [before (web-test/http:outcomes p)])
    (web:send-screen! c (haml (:p "waits")) "Tuna")
    (check-equal? 204 (post! "note"))
    (test-runner:wait-for-batch)
    (web-test/http:confirm! p sent)
    (set! applied (cadr (web-test/http:next p 1)))
    (check-equal? before (web-test/http:outcomes p))
    (web:send-screen! c (haml (:p "waits")) "Tuna")
    (web-test/http:confirm! p applied)
    (set! applied (cadr (web-test/http:next p 1)))
    (check-equal? (+ (car before) 1) (car (web-test/http:outcomes p)))
    (web-test/http:confirm! p applied)
    (web:send-screen! c (haml (:p "waits")) "Tuna")
    (check-equal? #f (pair? (web-test/http:next p 1)))))
