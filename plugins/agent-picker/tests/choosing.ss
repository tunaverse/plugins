#!tuna
(import (tuna) (test) (test-user) (test-runner) (ask) (options) (buffers) (views) (layout) (keys) (minibuffer) (completion) (completion-list)
        (agents) (agents looking) (agents-test) (actions) (agent-picker) (completion-test picking))

(define shop (string-append agents-test:home "/shop/"))
(define api (string-append agents-test:home "/api/"))

(for-each (lambda (folder) (system (string-append "git init -q " folder))) (list shop api))
(system (string-append "cd " api " && git -c user.name=a -c user.email=a@b commit -q --allow-empty -m one && git worktree add -q ../retry"))

(define retry (string-append agents-test:home "/retry/"))

(define desk (buffers:make "desk" "the desk\n"))

(define (buffer-of name) (or (buffers:find name) (buffers:make name (string-append name "\n"))))

(define-syntax agent!
  (syntax-rules ()
    [(_ name by in clause ...)
     (agents-test:tell! name
       (agents:facts [title name] [program by] [folder in] [started agents-test:started] [buffer (buffer-of name)] clause ...))]))

(define idle (agents:activity idle))
(define working (agents:activity working))

(agent! "Read the docs" "Pi" shop [activity idle])
(agent! "Speed up images" "Claude" shop [activity working] [doing "make"])
(agent! "Changelog" "Claude" shop [activity idle] [turn (agents-test:finished "12 entries")])
(agent! "Drop a table" "Pi" api [activity working] [questions (list (agents:question 1 "Run psql?" agents-test:yes-or-no))])
(agent! "Bump TLS" "Codex" shop [activity idle] [turn (agents-test:failed "Overloaded")])
(agent! "Retry payments" "Claude" retry [activity working] [questions (list (agents:question 1 "May I?"))])
(agents:set-aside (agent! "Later" "Pi" shop [activity working] [questions (list (agents:question 1 "Which?"))]))

(test-runner:wait-for-value "retry" (lambda () (exists agents:worktree (agents:all))))

(define (session) (completion-test/picking:session))

(define (matches)
  (let ([s (session)])
    (test-runner:wait-until (lambda () (not (completion:session-busy? s))))
    (let ([ms (completion:session-matches s)]) (map (lambda (k) (completion:matches-ref ms k)) (iota (completion:matches-count ms))))))

(define (titles) (map (lambda (m) (agents:title (completion:value (session) m))) (matches)))

(define (rows)
  (let ([s (session)])
    (map (lambda (m) (list (completion:title s m) (completion:row-prefix s m) (completion:text s m) (completion:annotation s m))) (matches))))

(define (open!)
  (layout:switch-to-buffer desk)
  (test-user:press! "C-x A"))

(define (shown) (buffers:name (views:buffer (car (layout:views)))))

(define (statuses) (map agents:status (agents:all)))

(test "C-x A lists the agents by state, those that need you in the order C-x a takes them, in columns with their age before them"
  (open!)
  (check-equal?
    '(("Needs you" (shadow . " now") "Drop a table     api        Pi" ((warning . "Asks: Run psql?")))
      ("Needs you" (shadow . " now") "Retry payments   api retry  Claude" ((warning . "Asks: May I?")))
      ("Needs you" (shadow . " now") "Bump TLS         shop       Codex" ((error . "Failed: Overloaded")))
      ("Finished" (shadow . " now") "Changelog        shop       Claude" ((success . "Finished: 12 entries")))
      ("Working" (shadow . " now") "Speed up images  shop       Claude" ((shadow . "Working: make")))
      ("Working" (shadow . " now") "Later            shop       Pi" ((warning . "Asks: Which?")))
      ("Idle" (shadow . " now") "Read the docs    shop       Pi" ((shadow . "Idle"))))
    (rows))
  (check-equal? '() (completion-test/picking:quit!)))

(test "typed words match title, project, worktree and program in any order, and not what the agent asks"
  (define (typed text)
    (open!)
    (test-user:type! text)
    (let ([found (titles)])
      (completion-test/picking:quit!)
      found))
  (check-equal? '("Changelog" "Speed up images") (typed "claude shop"))
  (check-equal? '("Retry payments") (typed "clau retry pay"))
  (check-equal? '("Drop a table") (typed "table api"))
  (check-equal? '() (typed "psql")))

(test "n, f, w and i, each with a space, narrow it to those that need you, finished, work or are idle"
  (define (narrowed key)
    (open!)
    (test-user:type! key)
    (test-user:press! "SPC")
    (let ([found (titles)])
      (completion-test/picking:quit!)
      found))
  (check-equal? '(("Drop a table" "Retry payments" "Bump TLS") ("Changelog") ("Speed up images" "Later") ("Read the docs"))
                (map narrowed '("n" "f" "w" "i"))))

(test "each agent is previewed, which is no look at it; C-g puts the buffer back and RET opens the agent, which is one"
  (let ([before (statuses)])
    (open!)
    (matches)
    (check-equal? "Drop a table" (shown))
    (test-user:press! "C-n")
    (test-user:press! "C-n")
    (check-equal? "Bump TLS" (shown))
    (test-user:press! "C-n")
    (check-equal? "Changelog" (shown))
    (check-equal? '() (completion-test/picking:quit!))
    (check-equal? '("desk" #f) (list (shown) (views:previewing? (layout:selected-view))))
    (check-equal? before (statuses))
    (agents-test:take-done!)
    (open!)
    (test-user:type! "changelog")
    (matches)
    (test-user:press! "RET")
    (check-equal? '((open "Changelog")) (agents-test:take-done!))
    (check-equal? #f (views:previewing? (layout:selected-view)))
    (check-equal? (agents:status-name idle) (agents:status (agents-test:agent "Changelog")))))

(test "the list holds still while agents change, come and go"
  (open!)
  (let ([before (titles)])
    (test-user:press! "C-n")
    (agents-test:tell! "New one" (agents-test:working "New one"))
    (agent! "Read the docs" "Pi" shop [activity idle] [turn (agents-test:failed "No")])
    (agents:gone! agents-test:source "Speed up images")
    (test-user:settle)
    (check-equal? before (titles))
    (check-equal? "Retry payments" (agents:title (completion:value (session) (completion:selected (session)))))
    (completion-test/picking:quit!))
  (open!)
  (check-equal? '("Drop a table" "Retry payments" "Bump TLS" "Read the docs" "Later" "New one" "Changelog") (titles))
  (completion-test/picking:quit!))

(define (act! typed key)
  (open!)
  (test-user:type! typed)
  (matches)
  (agents-test:take-done!)
  (test-user:press! "C-.")
  (test-user:press! key))

(test "C-. acts on the agent selected, not on the one in the window, and its questions wait for you"
  (act! "new" "k")
  (check-equal? '((stop "New one")) (agents-test:take-done!))
  (act! "drop" "a")
  (check (minibuffer:current-prompt))
  (test-user:press! "y")
  (check-equal? '((answer "Drop a table" 1 #t)) (agents-test:take-done!))
  (act! "drop" "K")
  (check-equal? '() (agents-test:take-done!))
  (test-user:press! "y")
  (check-equal? '((end "Drop a table")) (agents-test:take-done!))
  (act! "bump" "s")
  (check-equal? #f (agents:needs-you? (agents-test:agent "Bump TLS")))
  (act! "bump" "r")
  (minibuffer:set-input! (minibuffer:current-prompt) "Raise TLS")
  (test-user:press! "RET")
  (check-equal? "Raise TLS" (agents:title (agents-test:agent "Bump TLS"))))

(test "with no agent there is nothing to choose"
  (for-each (lambda (a) (agents:mark-seen! a) (agents:gone! agents-test:source (cadr (agents:id a)))) (agents:all))
  (for-each agents:mark-seen! (agents:all))
  (check-equal? '("No agent is running") (map condition-message (test-runner:reports-during (lambda () (test-user:press! "C-x A"))))))
