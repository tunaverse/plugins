(import (tuna) (test) (processes) (agents) (agents-test))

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
  (check-equal? (list (list (at "shop/") "shop" #f) (list (at "shop/") "shop" "shop-fix") (list (at "alone/") "alone" #f))
    (map (lambda (folder) (place (agent-in folder))) '("shop/web" "shop-fix" "alone"))))

(test "an agent keeps its project once its worktree is deleted"
  (git! "shop" "worktree" "remove" "--force" (at "shop-fix"))
  (agents-test:tell! "shop-fix" (agents:facts [program "Fake"] [folder (at "shop-fix")] [activity (agents:activity working)]))
  (check-equal? (list (at "shop/") "shop" "shop-fix") (place (agents-test:agent "shop-fix"))))
