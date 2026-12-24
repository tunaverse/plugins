#!tuna
(import (tuna) (test) (test-runner) (test-user) (agents) (agents-test) (options) (buffers) (views) (layout) (agent-list) (agent-list-test))

(define shop agent-list-test:shop)
(define api agent-list-test:api)
(define rows agent-list-test:rows)
(define at agent-list-test:at)
(define go! agent-list-test:go!)
(define press! agent-list-test:press!)
(define list! agent-list-test:list!)
(define forget-all! agent-list-test:forget-all!)
(define take-done! agent-list-test:take-done!)

(agent-list-test:make-projects!)

(define (said-during thunk)
  (map cadr (test-runner:shown-reports-during thunk)))

(define (three!)
  (forget-all!)
  (agent-list-test:asks "A" api "one")
  (agent-list-test:asks "B" api "two")
  (agent-list-test:idle "C" shop)
  (list!)
  (take-done!))

(test "point stays on its agent as rows come above it, and as it asks, works and finishes"
  (three!)
  (go! "C")
  (agent-list-test:asks "D" api "three")
  (check-equal? "C" (at))
  (for-each
    (lambda (change!) (change!) (check-equal? "C" (at)))
    (list (lambda () (agent-list-test:asks "C" shop "four"))
          (lambda () (agent-list-test:working "C" shop))
          (lambda () (agent-list-test:idle "C" shop [turn (agents-test:finished)])))))

(test "when the row on top goes, point goes with its agent to the project's row, so s twice sets aside one agent and puts it back"
  (three!)
  (go! '(needs "A"))
  (press! "s")
  (check-equal? '("A" (needs (needs "B"))) (list (at) (list-head (rows) 2)))
  (press! "s")
  (check-equal? '("A" #f #f) (list (at) (agents:aside? (agent-list-test:agent "A")) (agents:aside? (agent-list-test:agent "B")))))

(test "it goes to the project's heading when the project is closed"
  (three!)
  (go! '("api"))
  (press! "TAB")
  (go! '(needs "A"))
  (press! "s")
  (check-equal? '("api") (at))
  (check-equal? '("K is undefined") (said-during (lambda () (press! "K"))))
  (press! "TAB"))

(test "K once the list shows the next agent at point ends that one, and no other"
  (forget-all!)
  (agent-list-test:idle "A" shop)
  (agent-list-test:idle "B" shop)
  (agent-list-test:idle "C" shop)
  (list!)
  (go! "A")
  (press! "K")
  (check-equal? '(((end "A")) "B" ("B" "C")) (list (take-done!) (at) (rows)))
  (press! "K")
  (check-equal? '(((end "B")) ("C")) (list (take-done!) (rows))))

(test "while the list is not selected point follows you to the agent whose window you turn to, on top while it needs you"
  (three!)
  (agent-list-test:desk!)
  (layout:switch-to-buffer (buffers:find "C"))
  (test-user:settle)
  (check-equal? "C" (at))
  (layout:switch-to-buffer (buffers:find "B"))
  (test-user:settle)
  (check-equal? '(needs "B") (at))
  (agent-list-test:working "B" api)
  (check-equal? "B" (at))
  (buffers:with-buffer (agent-list-test:tree) (options:set-local! agent-list:follow? #f))
  (layout:switch-to-buffer (buffers:find "C"))
  (test-user:settle)
  (check-equal? "B" (at))
  (buffers:with-buffer (agent-list-test:tree) (options:unset-local! agent-list:follow?)))
