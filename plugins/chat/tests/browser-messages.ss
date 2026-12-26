#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (design-tokens) (views) (chat) (chat conversation) (chat-test fake-talks) (chat-test fake-agents) (chat-test)
        (views-test settled))

(define page (test-browser:open (page-options [width 1200] [height 600] [color-scheme (color-scheme light)])))

(define (evaluate js)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Runtime.evaluate"
        (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t))))))

(evaluate views-test/settled:install-js)

(define e (chat-test/fake-talks:start 'echo (getenv "HOME")))

(define b (chat/conversation:buffer e))

;; A view scrolls no further than its content ends, so the messages after
;; the one put on the top line fill the view whatever the text size.
(for-each
  (lambda (i)
    (chat-test/fake-talks:add! e 'user (format "Question ~a" i))
    (chat-test/fake-talks:reply! e (apply string-append (map (lambda (j) (format "Line ~a of answer ~a.\n\n" j i)) (iota 6)))))
  (iota 40))

(define (view-selector) (format "[data-view=\"~a\"]" (views:id (chat-test:view))))

;; The message's line is the first the view shows, its padding above it,
;; or stands a row lower, clear of the message that showed over the top. A place laid on rows the
;; page has not been drawn takes the page one more trip, to ask for them,
;; and no screen is in flight while its ask is on the way, so the page is
;; read once its view has settled.
(define (on-top? text)
  (test-browser:wait-for-applied page)
  (evaluate (format "window.__settled(~a)" (views:id (chat-test:view))))
  (let ([view (view-selector)] [messages (string-append (view-selector) " .chat-user-message")])
    (test-browser:call
      (lambda ()
        (let ([top (rectangle-y (element-box (car (page-query page view))))]
              [message (find (lambda (m) (equal? text (element-text m))) (page-query page messages))])
          (and message
               (let ([box (element-box message)])
                 (<= (- (rectangle-y box) 22) top (+ (rectangle-y box) (rectangle-height box))))))))))

(test "n and p put your message at the view's top, from a message above it on screen or below it"
  (chat/conversation:show! e)
  (test-browser:wait-for-applied page)
  (chat-test:at! b "Question 3")
  (test-browser:press! page "n")
  (check (on-top? "Question 4"))
  (chat-test:at! b "Line 1 of answer 28")
  (test-browser:wait-for-applied page)
  (test-browser:press! page "p")
  (check (on-top? "Question 28")))
