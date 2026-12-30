#!tuna
(import (tuna) (test) (test-runner) (test-user) (agents) (agents-test) (options) (buffers) (views) (layout) (agent-list) (agent-list-test))

(define shop agent-list-test:shop)
(define api agent-list-test:api)
(define retry agent-list-test:retry)
(define rows agent-list-test:rows)
(define text agent-list-test:text)
(define buttons agent-list-test:buttons)
(define press! agent-list-test:press!)
(define list! agent-list-test:list!)
(define desk! agent-list-test:desk!)
(define forget-all! agent-list-test:forget-all!)

(agent-list-test:make-projects!)

(define failed agents-test:failed)
(define finished agents-test:finished)

(test "with no agent the list says so and offers to start one; nothing asks for you"
  (desk!)
  (list!)
  (check-equal? '(empty) (rows))
  (check-equal? '("No agent is running" #f) (list (text 'empty "agent-list-note") (agent-list-test:badge))))

(define (some!)
  (agent-list-test:idle "Read the docs" shop)
  (agent-list-test:working "Images" shop [doing "make images"])
  (agent-list-test:asks "Drop a table" api "one")
  (agent-list-test:asks "Payments" retry "two" "three")
  (agent-list-test:idle "Bump TLS" api [turn (failed "Overloaded")])
  (agent-list-test:idle "Changelog" shop [turn (finished "12 entries\nand more")]))

(test "those that need you are on top, the longest wait first; below, each agent keeps its place in its project, worktrees and all"
  (some!)
  (test-runner:wait-for-value
    '(needs (needs "Drop a table") (needs "Payments") (needs "Bump TLS")
      ("api") "Drop a table" "Payments" "Bump TLS"
      ("shop") "Read the docs" "Images" "Changelog")
    rows)
  (check-equal? '("Needs you" "3" "3") (list (text 'needs "agent-list-group") (text 'needs "agent-list-count") (agent-list-test:badge))))

(test "a row on top says where, since when and what; the one in the project shrinks to its mark, which still says how the agent is, and its title"
  (check-equal? "api · now Asks one?" (text '(needs "Drop a table") "agent-list-line"))
  (check-equal? "api · retry · now Asks (1 of 2) two?" (text '(needs "Payments") "agent-list-line"))
  (check-equal? "api · now Failed Overloaded" (text '(needs "Bump TLS") "agent-list-line"))
  (check-equal? '(#f "Asks") (list (text "Drop a table" "agent-list-line") (test-user:element-attribute (agent-list-test:part "Drop a table" "agent-list-mark") "aria-label")))
  (check-equal? "Payments\nAsks (1 of 2): two?\nFake in ~/retry/" (test-user:element-attribute (agent-list-test:part "Payments" "agent-list-agent") "title")))

(test "every other row says what its agent does, or how it is and what it said last, its program and its age"
  (check-equal? '("make images" "Fake" "now") (map (lambda (class) (text "Images" class)) '("agent-list-what" "agent-list-program" "agent-list-age")))
  (check-equal? "Finished 12 entries" (text "Changelog" "agent-list-what"))
  (check-equal? "Idle" (text "Read the docs" "agent-list-what")))

(test "a row's buttons are what can be done now, each titled with its key"
  (check-equal? '("Answer  a" "Set aside  s" "End  K") (buttons '(needs "Drop a table")))
  (check-equal? '("Set aside  s" "End  K") (buttons "Bump TLS"))
  (check-equal? '("Set aside  s" "End  K") (buttons "Changelog"))
  (check-equal? '("Stop its turn  k" "End  K") (buttons "Images"))
  (check-equal? '("End  K") (buttons "Read the docs"))
  (check-equal? '("Start an agent here  +") (buttons '("shop")))
  (agent-list-test:working "Images" shop [doing "make images"] [stoppable? #f])
  (check-equal? '("End  K") (buttons "Images"))
  (agent-list-test:working "Images" shop [doing "make images"]))

(test "an agent can be ended from its row whether or not it was looked at, though a subagent of it failed or still works"
  (agent-list-test:idle "Dingo" shop [turn (agents-test:finished)]
    [subagents (list (cons 1 (agents-test:idle "Build" [turn (agents-test:failed)])))])
  (check-equal? '("Set aside  s" "End  K") (buttons "Dingo"))
  (agents:mark-seen! (agent-list-test:agent "Dingo"))
  (test-user:settle)
  (check-equal? '("End  K") (buttons "Dingo"))
  (agent-list-test:idle "Dingo" shop [subagents (list (cons 1 (agents:facts [title "Build"] [program "Sub"] [folder shop] [activity (agents:activity working)])))])
  (test-user:settle)
  (check-equal? '("1 subagent working" ("End  K")) (list (agents:status-text (agent-list-test:agent "Dingo")) (buttons "Dingo")))
  (agent-list-test:gone! "Dingo"))

(test "an agent set aside leaves the top, and its row says again what it asks, with a button that puts it back"
  (list!)
  (agent-list-test:go! '(needs "Drop a table"))
  (press! "s")
  (check-equal? '(needs (needs "Payments") (needs "Bump TLS") ("api") "Drop a table" "Payments" "Bump TLS" ("shop") "Read the docs" "Images" "Changelog") (rows))
  (check-equal? '("Asks one?" ("Answer  a" "Put back  s" "End  K") "2")
    (list (text "Drop a table" "agent-list-what") (buttons "Drop a table") (agent-list-test:badge)))
  (press! "s")
  (check-equal? '(needs "Drop a table") (cadr (rows))))

(test "v groups by status, where each agent has one row that names its project, and v again by project"
  (list!)
  (press! "v")
  (check-equal? '(needs "Drop a table" "Payments" "Bump TLS" ("Finished") "Changelog" ("Working") "Images" ("Idle") "Read the docs") (rows))
  (check-equal? '("Asks (1 of 2) two?" "api · retry") (list (text "Payments" "agent-list-what") (text "Payments" "agent-list-place")))
  (press! "v")
  (check-equal? '("api") (list-ref (rows) 4)))

(test "c shows one line for each agent but those on top"
  (press! "c")
  (check-equal? '(#f "now" "Working") (list (text "Images" "agent-list-line") (text "Images" "agent-list-age") (test-user:element-attribute (agent-list-test:part "Images" "agent-list-mark") "aria-label")))
  (check (text '(needs "Payments") "agent-list-line"))
  (press! "c")
  (check (text "Images" "agent-list-line")))

(test "a closed project counts its agents and shows the mark of the one that needs you most; its agents still ask on top"
  (agent-list-test:go! '("api"))
  (press! "TAB")
  (check-equal? '(("api") ("shop")) (filter pair? (list-tail (rows) 4)))
  (check-equal? '("3" "Asks") (list (text '("api") "agent-list-count") (test-user:element-attribute (agent-list-test:part '("api") "agent-list-mark") "aria-label")))
  (press! "TAB"))

(test "subagents open under their agent, with what they do and no button but the one that answers"
  (agent-list-test:working "Images" shop
    [subagents (list (cons 1 (agents:facts [title "Scout"] [program "Sub"] [folder shop] [activity (agents:activity working)] [doing "grep"])))])
  (check (not (member "Scout" (rows))))
  (agent-list-test:go! "Images")
  (press! "<right>")
  (check (member "Scout" (rows)))
  (check-equal? '("grep" ()) (list (text "Scout" "agent-list-what") (buttons "Scout")))
  (press! "<left>")
  (check (not (member "Scout" (rows)))))

(test "with one project and nobody that needs you there are no headings"
  (forget-all!)
  (agent-list-test:idle "One" shop)
  (agent-list-test:idle "Two" shop [turn (finished)])
  (check-equal? '(("One" "Two") "•") (list (rows) (agent-list-test:badge)))
  (agents:mark-seen! (agent-list-test:agent "Two"))
  (test-user:settle)
  (check-equal? #f (agent-list-test:badge)))

(test "a title that changes shows, and a new agent takes its place by when it started"
  (agent-list-test:tell! "One" (agents:facts [title "First"] [program "Fake"] [folder shop] [started agents-test:started] [activity (agents:activity idle)]))
  (check-equal? '("First" "Two") (rows))
  (forget-all!)
  (check-equal? '(empty) (rows)))

(test "what a program sends is text: markup in a title and a question is drawn as it is"
  (agent-list-test:tell! "x" (agents:facts [title "<b>bold</b>"] [program "Fake"] [folder shop] [activity (agents:activity working)] [questions (list (agents:question 1 "<script>?"))]))
  (check-equal? '("<b>bold</b>" "shop · now Asks <script>?") (map (lambda (class) (text '(needs "<b>bold</b>") class)) '("agent-list-title" "agent-list-line")))
  (forget-all!))
