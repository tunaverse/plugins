#!tuna
(import (tuna) (test) (test-user) (test-browser) (cdp page) (agents) (views) (layout) (chat) (chat conversation) (chat source)
        (chat-test fake-talks) (chat-test fake-agents) (chat-test) (views-test settled))

(define home (getenv "HOME"))

(define page (test-browser:open (page-options [width 1000] [height 500])))

(views-test/settled:evaluate page views-test/settled:install-js)

(define t (chat-test/fake-talks:start 'echo home))

(define child (chat-test/fake-talks:hidden 'echo home))

(chat-test/fake-talks:talk-items-set! child (list (vector 0 'reply "The child's answer")))

(chat-test/fake-talks:talk-views-set! t (lambda (keys) child))

(define (settle!)
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id (chat-test:view))))

(define (in-view js)
  (views-test/settled:evaluate page
    (format "(() => { const view = document.getElementById('view-~a'); const box = view.shadowRoot.getElementById('scroller'); return ~a; })()"
      (views:id (chat-test:view)) js)))

(define (at-end?) (in-view "box.scrollTop >= box.scrollHeight - box.clientHeight - 1"))

(define (long i)
  (apply string-append (map (lambda (j) (format "Line ~a of answer ~a.\n\n" j i)) (iota 40))))

(define (reply! i) (chat-test/fake-talks:reply! t (long i)))

(chat/conversation:show! t)

(settle!)

(reply! 0)

(chat-test/fake-talks:subagents! t
  (list (cons "w" (agents:facts [title "Watched"] [program "Sub"] [folder home] [activity (agents:activity working)] [doing #f] [subagents '()]))))

(settle!)

(define (open-subagent!)
  (test-browser:click! page (car (test-browser:call (lambda () (page-query page ".chat-subagent-title")))))
  (settle!)
  (check-equal? '() (vector->list (in-view "[...view.querySelectorAll('.chat-prompt')].map(e => '')"))))

(define (back!)
  (test-browser:press! page "q")
  (settle!))

(test "back from a subagent, a chat left at its end is at its end, with what came meanwhile; one left further up is where it was"
  (check (at-end?))
  (open-subagent!)
  (reply! 1)
  (back!)
  (check (at-end?))
  (check (string=? "Line 39 of answer 1." (in-view "[...view.querySelectorAll('.chat-reply .line')].at(-1).textContent")))
  (test-browser:call (lambda () (page-wheel! page (make-point 200 200) 0 -400)))
  (settle!)
  (let ([before (in-view "box.scrollTop")])
    (check (not (at-end?)))
    (open-subagent!)
    (reply! 2)
    (back!)
    (check-equal? before (in-view "box.scrollTop"))))

(test "a chat hidden at its end by chat:toggle is at its end when toggled back, and follows what comes"
  (test-browser:call (lambda () (page-wheel! page (make-point 200 200) 0 100000)))
  (settle!)
  (check (at-end?))
  (chat-test:run! chat:toggle)
  (check (not (eq? (chat/conversation:buffer t) (views:buffer (layout:selected-view)))))
  (reply! 3)
  (chat-test:run! chat:toggle)
  (settle!)
  (check (at-end?))
  (reply! 4)
  (settle!)
  (check (at-end?)))

(test "a chat with a conversation from before shows its end the first time it is shown, and follows what comes"
  (let ([old (chat-test/fake-talks:start 'echo home)])
    (for-each (lambda (i) (chat-test/fake-talks:reply! old (long i))) (iota 4))
    (chat/conversation:show! old)
    (settle!)
    (check (at-end?))
    (chat-test/fake-talks:reply! old (long 4))
    (settle!)
    (check (at-end?))))
