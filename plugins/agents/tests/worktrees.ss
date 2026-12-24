#!tuna
(import (tuna) (test) (test-runner) (hooks) (processes) (agents) (agents-test))

(define (at name) (string-append agents-test:home "/" name))

(define (git! folder . arguments)
  (let-values ([(status output errors)
                (processes:run "git" (append '("-c" "user.name=Ada" "-c" "user.email=ada@example.org") arguments) #f
                  (processes:options [directory (at folder)]))])
    (check-equal? 0 status)))

(for-each (lambda (name) (mkdir (at name))) '("shop" "shop/web" "alone"))
(git! "shop" "init" "-q")
(git! "shop" "commit" "-qm" "one" "--allow-empty")
(git! "shop" "worktree" "add" "-q" "--detach" (at "shop-fix"))

(define (place a) (list (agents:project a) (agents:project-name (agents:project a)) (agents:worktree a)))

(define (agent-in folder)
  (agents-test:tell! folder (agents:facts [program "Fake"] [folder (at folder)] [activity (agents:activity idle)])))

(test "an agent's project is its repository's, whichever worktree it works in, and its worktree is named"
  (let* ([told '()] [told! (lambda (a) (set! told (cons (list a (agents:project a) (agents:worktree a)) told)))]
         [agents (begin (hooks:add! agents:changed told!) (map agent-in '("shop/web" "shop-fix" "alone")))])
    (check (member (list (car agents) (at "shop/web/") #f) told))
    (test-runner:wait-for-value (list (list (at "shop/") "shop" #f) (list (at "shop/") "shop" "shop-fix") (list (at "alone/") "alone" #f))
      (lambda () (map place agents)))
    (test-runner:wait-until (lambda () (and (member (list (car agents) (at "shop/") #f) told) (member (list (cadr agents) (at "shop/") "shop-fix") told))))
    (hooks:remove! agents:changed told!)))

(define (fake-in folder) (agents:facts [program "Fake"] [folder (at folder)] [activity (agents:activity idle)]))

(test "an agent that starts where another is has its project at once, and is not told of again when it is found"
  (let* ([told 0] [told! (lambda (a) (set! told (+ told 1)))]
         [second (agents-test:tell! "second" (fake-in "shop/web"))])
    (hooks:add! agents:changed told!)
    (check-equal? (at "shop/") (agents:project second))
    (agents:project-of (at "shop/web"))
    (test-runner:wait-for-batch)
    (hooks:remove! agents:changed told!)
    (check-equal? (list 0 (at "shop/")) (list told (agents:project second)))
    (agents-test:tell! "fix-2" (fake-in "shop-fix"))
    (check-equal? (at "shop/") (agents:project (agents-test:agent "fix-2")))))

(test "an agent in a folder below another's, which is in no project, is never shown in that folder"
  (mkdir (at "alone/new"))
  (let ([a (agents-test:tell! "new" (fake-in "alone/new"))])
    (check-equal? (at "alone/new/") (agents:project a))
    (agents:project-of (at "alone/new"))
    (test-runner:wait-for-batch)
    (check-equal? (at "alone/new/") (agents:project a))))

(test "a subagent told of before its agent's project is found has that project too"
  (let ([a (agents-test:tell! "early"
             (agents:facts [program "Fake"] [folder (at "shop-fix")] [activity (agents:activity working)]
                           [subagents (list (cons 1 (agents:facts [program "Fake"] [folder (at "shop-fix")] [activity (agents:activity working)])))]))])
    (test-runner:wait-for-value (list (at "shop/") "shop" "shop-fix") (lambda () (place (car (agents:children a)))))))

(test "an agent keeps its project once its worktree is deleted"
  (git! "shop" "worktree" "remove" "--force" (at "shop-fix"))
  (agents-test:tell! "shop-fix" (agents:facts [program "Fake"] [folder (at "shop-fix")] [activity (agents:activity working)]))
  (check-equal? (list (at "shop/") "shop" "shop-fix") (place (agents-test:agent "shop-fix"))))
