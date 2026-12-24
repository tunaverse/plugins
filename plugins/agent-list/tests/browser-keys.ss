#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (design-tokens) (agents) (agents-test) (ask) (commands) (keys) (options) (buffers) (views) (layout) (agent-list)
        (agent-list-test) (web-test relay) (views-test settled))

(define shop agent-list-test:shop)
(define at agent-list-test:at)
(define take-done! agent-list-test:take-done!)

(agent-list-test:make-projects!)

(define page (test-browser:open (page-options [width 900] [height 500]) web-test/relay:script))

(views-test/settled:evaluate page views-test/settled:install-js)

(define (relay js) (views-test/settled:evaluate page (string-append "window.__relay." js)))

(define (settle!)
  (test-user:settle)
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id (agent-list-test:view))))

(define (page-titles)
  (map (lambda (e) (test-browser:call (lambda () (element-text e)))) (test-browser:call (lambda () (page-query page ".agent-list-title")))))

(define (said-during thunk) (map cadr (test-runner:shown-reports-during thunk)))

(define last-taken? #f)

(commands:define-command (take-last) "Notes that every key before its own was taken." (set! last-taken? #t))

(keys:bind! keys:global "<f9>" take-last)

;; test-browser:press! waits until the page has applied what a key did,
;; which this page is kept from.
(define (type! . keys)
  (set! last-taken? #f)
  (for-each (lambda (key) (test-browser:call (lambda () (apply page-press! page key)))) (append keys '(("F9"))))
  (test-runner:wait-until (lambda () last-taken?))
  (test-user:settle))

(define act (list "." (modifiers control)))

(define asked '())

(options:set! ask:line-reader (lambda (question . more) (set! asked (cons question asked)) "New")
              ask:y-or-n-reader (lambda (question) (set! asked (cons question asked)) #t))

(define (start!)
  (agent-list-test:forget-all!)
  (for-each (lambda (name) (agent-list-test:idle name shop)) '("A" "B" "C"))
  (agent-list-test:list!)
  (agent-list-test:go! "A")
  (settle!)
  (set! asked '())
  (take-done!))

;; The page still shows A at point though B is there in Tuna.
(define (with-a-gone-unseen thunk)
  (relay "holdStream()")
  (agent-list-test:gone! "A")
  (test-runner:wait-until (lambda () (> (relay "chunks.length") 0)))
  (check-equal? "B" (at))
  (check-equal? '("A" "B" "C") (page-titles))
  (thunk)
  (relay "sendStream()")
  (settle!))

(test "a key typed while the page shows an agent at point that has gone goes to that agent, by itself, after C-. and in the menu, and to no other"
  (for-each
    (lambda (keys said)
      (start!)
      (with-a-gone-unseen (lambda () (check-equal? (list keys said) (list keys (said-during (lambda () (apply type! keys)))))))
      (check-equal? (list keys '() '() "B") (list keys (take-done!) asked (at))))
    (list '(("K")) '(("k")) '(("a")) '(("s")) '(("r")) '(("K") ("K")) (list act '("K")) '(("?") ("K")) '(("?") ("r")))
    '(("A has ended") ("A is not working") ("A asks nothing") ("A has ended") ("A has ended") ("A has ended" "A has ended") ("A has ended")
      ("A has ended") ("A has ended"))))

(test "RET then says how it ended and opens no other"
  (start!)
  (with-a-gone-unseen (lambda () (type! '("Enter"))))
  (check-equal? '((open "A")) (take-done!)))

(test "after a move to another row and back a key is for the agent there"
  (start!)
  (with-a-gone-unseen (lambda () (type! '("n") '("p") '("K"))))
  (check-equal? '((end "B")) (take-done!)))

(test "a second agent that goes before the page shows it leaves the key with the first"
  (start!)
  (with-a-gone-unseen
    (lambda ()
      (agent-list-test:gone! "B")
      (check-equal? "C" (at))
      (check-equal? '("A has ended") (said-during (lambda () (type! '("K")))))))
  (check-equal? '() (take-done!)))

(test "once the page shows the next agent at point a key goes to that one"
  (for-each
    (lambda (keys done)
      (start!)
      (agent-list-test:gone! "A")
      (settle!)
      (check-equal? '("B" "C") (page-titles))
      (test-browser:press! page keys)
      (test-user:settle)
      (check-equal? (list keys done) (list keys (take-done!))))
    '("RET" "K" "C-. K" "? K")
    '(((open "B")) ((end "B")) ((end "B")) ((end "B")))))
