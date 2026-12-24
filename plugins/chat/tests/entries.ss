#!tuna
(import (tuna) (test) (test-user) (views) (document) (buffers) (chat) (chat conversation) (chat-test) (chat-test fake-talks) (chat-test fake-workers))

(define t (chat-test/fake-talks:start 'worker (getenv "HOME")))

(chat/conversation:show! t)

(define b (chat/conversation:buffer t))

(define (ask! id answers)
  (chat-test/fake-talks:ask! t id "Settle these" answers)
  (test-user:settle)
  (chat-test:at! b "Settle these"))

(define (answered) (chat-test/fake-talks:talk-answered t))

(define (chosen)
  (map test-user:element-text
       (filter (lambda (el) (test-user:element-attribute el "data-chosen")) (test-user:elements (test-user:screen) "chat-option"))))

(define (line-at-point)
  (let* ([doc (buffers:document b)] [p (views:point (chat-test:view))])
    (buffers:text-between doc (document:line-start doc (document:line doc p)) p)))

(test "keys alone answer a question of several entries: a digit chooses one and goes on, words go in a field, SPC marks any number, and the button answers all"
  (ask! "e1" '())
  (test-user:press! "TAB 2")
  (check-equal? '("Blue (2)") (chosen))
  (test-user:type! "It is calm")
  (test-user:press! "RET")
  (test-user:press! "SPC C-n SPC")
  (check-equal? '("Blue (2)" "Small (1)" "Large (2)") (chosen))
  (test-user:press! "SPC TAB TAB RET")
  (check-equal? '((("1" ("Blue") "") ("2" () "It is calm") ("3" ("Small") ""))) (answered))
  (check-equal? '() (test-user:elements (test-user:screen) "chat-question")))

(test "words beside a choice are told with it, and are one more of several"
  (ask! "e2" '())
  (test-user:press! "TAB 1")
  (test-user:type! "x")
  (test-user:press! "RET TAB")
  (test-user:type! "huge")
  (chat-test:at! b "Settle these")
  (test-user:press! "TAB TAB")
  (test-user:type! "but dark")
  (test-user:click-element! (car (test-user:elements (test-user:screen) "ui-button")))
  (check-equal? '(("1" ("Red") "but dark") ("2" () "x") ("3" () "huge")) (car (answered))))

(test "a click chooses; the button says what has no answer yet and goes there, and nothing is answered"
  (ask! "e3" '())
  (let ([before (answered)])
    (test-user:click-element! (car (test-user:elements (test-user:screen) "chat-option")))
    (check-equal? '("Red (1)") (chosen))
    (check-equal? '("this has no answer yet")
      (chat-test:reports-during (lambda () (test-user:click-element! (car (test-user:elements (test-user:screen) "ui-button"))))))
    (check-equal? before (answered))
    (test-user:type! "Because")
    (test-user:click-element! (car (test-user:elements (test-user:screen) "ui-button")))
    (check-equal? '(("1" ("Red") "") ("2" () "Because") ("3" () "")) (car (answered)))))

(test "a question with a list of answers and a field takes either; TAB goes from the one to the other"
  (ask! "e4" 'both)
  (test-user:press! "TAB 2")
  (check-equal? 'blue (car (answered)))
  (ask! "e5" 'both)
  (test-user:press! "TAB TAB")
  (test-user:type! "Green")
  (test-user:press! "RET")
  (check-equal? "Green" (car (answered))))
