(import (tuna) (test) (test-runner) (test-user) (agents) (agents-test) (options) (buffers) (files) (views) (layout) (agent-list) (agent-list-test))

(define shop agent-list-test:shop)
(define api agent-list-test:api)
(define rows agent-list-test:rows)
(define press! agent-list-test:press!)
(define list! agent-list-test:list!)

(agent-list-test:make-projects!)

(define (file! path) (call-with-output-file path (lambda (p) (put-string p "text\n")) 'replace) (files:visit path))

(define shop-file (file! (string-append shop "a.txt")))
(define retry-file (file! (string-append agent-list-test:retry "b.txt")))

(define (turn-to! b)
  (layout:select! (agent-list-test:user))
  (layout:switch-to-buffer b)
  (test-user:settle))

(define (scope-shown) (test-user:element-text (car (agent-list-test:elements "agent-list-scope"))))

(agent-list-test:idle "Read the docs" shop)
(agent-list-test:asks "Drop a table" api "one")
(agent-list-test:asks "Payments" agent-list-test:retry "two")

(test "S shows this project alone, worktrees and all, under its name, and says how many others need you; the count stays"
  (turn-to! retry-file)
  (list!)
  (check-equal? "every project" (scope-shown))
  (press! "S")
  (check-equal? '("api" (needs (needs "Drop a table") (needs "Payments") ("api") "Drop a table" "Payments")) (list (scope-shown) (rows)))
  (turn-to! shop-file)
  (check-equal? '("shop" (needs elsewhere ("shop") "Read the docs") "2") (list (scope-shown) (rows) (agent-list-test:badge)))
  (check-equal? "2 need you elsewhere" (agent-list-test:text 'elsewhere "agent-list-note")))

(test "RET on the others, or a click, shows every agent"
  (list!)
  (agent-list-test:go! 'elsewhere)
  (press! "RET")
  (check-equal? "every project" (scope-shown))
  (press! "S")
  (agent-list-test:click! (agent-list-test:part 'elsewhere "agent-list-note"))
  (check-equal? "every project" (scope-shown)))

(test "the button in the header goes to the next scope"
  (list!)
  (agent-list-test:click! (agent-list-test:button (car (agent-list-test:elements "split-header")) "Change which agents show"))
  (check-equal? "shop" (scope-shown))
  (press! "S"))

(test "a project without agents says so"
  (turn-to! agent-list-test:desk)
  (list!)
  (press! "S")
  (check-equal? '(needs elsewhere empty) (rows))
  (check-equal? (string-append "No agent in " (scope-shown)) (agent-list-test:text 'empty "agent-list-note"))
  (press! "S"))

(test "a scope of one's own; one that raises is told of once and leaves no agent out"
  (let ([mine (agent-list:scope "docs" (lambda (agent view) (string=? (agents:title agent) "Read the docs")))]
        [broken (agent-list:scope (lambda (view) (error 'title "no title")) (lambda (agent view) (error 'broken "no answer")))])
    (options:set! agent-list:scopes (list mine broken))
    (test-user:settle)
    (check-equal? '("docs" (needs elsewhere ("shop") "Read the docs")) (list (scope-shown) (rows)))
    (check-equal? '((title "no title")) (map (lambda (r) (list (car r) (cadr r))) (test-runner:shown-reports-during (lambda () (press! "S")))))
    (check-equal? '(needs (needs "Drop a table") (needs "Payments") ("api") "Drop a table" "Payments" ("shop") "Read the docs") (rows))
    (check-equal? '() (test-runner:shown-reports-during (lambda () (agent-list-test:working "Read the docs" shop))))
    (agent-list-test:go! '(needs "Payments"))
    (press! "S")
    (options:unset! agent-list:scopes)
    (test-user:settle)
    (check-equal? "every project" (scope-shown))
    (check-raises (test-runner:raised-with 'agent-list:scope "neither a string nor a procedure") (agent-list:scope 1 (lambda (a v) #t)))
    (check-raises (test-runner:raised-with 'agent-list:scope "not a procedure") (agent-list:scope "x" 1))))

(test "g finds the project again, as after git init in the folder you work in"
  (let ([new (file! (begin (system (string-append "mkdir -p " agents-test:home "/new/deep")) (string-append agents-test:home "/new/deep/c.txt")))])
    (turn-to! new)
    (list!)
    (press! "S")
    (check-equal? "deep" (scope-shown))
    (system (string-append "git init -q " agents-test:home "/new"))
    (press! "g")
    (check-equal? "new" (scope-shown))
    (press! "S")))

(test "a second list has a name, a scope and a grouping of its own"
  (let ([other (agent-list:buffer "Work")])
    (check (eq? other (agent-list:buffer "Work")))
    (check (not (eq? other (agent-list:buffer))))
    (check-raises (test-runner:raised-with 'agent-list:buffer "not a string") (agent-list:buffer 5))
    (layout:select! (agent-list-test:user))
    (layout:switch-to-buffer other)
    (press! "S v")
    (check-equal? '(project status) (map (lambda (b) (buffers:with-buffer b (agent-list:group-by))) (list (agent-list:buffer) other)))
    (check-equal? (list "every project" (agents:project-name agents-test:home)) (map test-user:element-text (agent-list-test:elements "agent-list-scope")))
    (turn-to! agent-list-test:desk)
    (buffers:kill! other)))
