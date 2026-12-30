#!tuna
(import (tuna) (test) (test-runner) (agents) (ask) (buffers) (commands) (keys) (hooks) (options) (tables) (modes) (layout) (agents-test))

(define (question id) (agents:question id (string-append "May I " id "?") agents-test:yes-or-no))

(define (asks name . ids) (agents-test:idle name [questions (map question ids)]))

(define (message-of thunk)
  (guard (c [(error? c) (condition-message c)])
    (thunk)
    'nothing))

(define asked '())

(define (answering answer) (lambda (text . more) (set! asked (cons text asked)) answer))

(define (take-asked!) (let ([all (reverse asked)]) (set! asked '()) all))

(define (go!)
  (agents:next)
  (map cadr (agents-test:take-done!)))

(test "C-x a runs agents:next, and action-keymap holds the commands on an agent"
  (check (eq? agents:next (keys:lookup-in (list keys:global) "C-x a")))
  (check-equal? #t
    (for-all (lambda (key command) (eq? command (keys:lookup-in (list agents:action-keymap) key)))
      '("RET" "a" "k" "K" "s" "r")
      (list agents:open agents:answer agents:stop agents:end agents:set-aside agents:rename))))

(test "next goes to the longest wait not looked at, then to failures, then to the finished, then round the waits left unanswered"
  (agents-test:tell! "done" (agents-test:idle "Done" [turn (agents-test:finished)]))
  (agents-test:tell! "failed" (agents-test:idle "Failed" [turn (agents-test:failed)]))
  (agents-test:tell! "one" (asks "One" "a"))
  (agents-test:tell! "two" (asks "Two" "a"))
  (agents-test:tell! "aside" (asks "Aside" "a"))
  (agents:set-aside (agents-test:agent "aside"))
  (check-equal? '(("one") ("two") ("failed") ("done") ("one") ("two") ("one"))
    (let loop ([n 0] [went '()]) (if (= n 7) (reverse went) (loop (+ n 1) (cons (go!) went)))))
  (agents-test:tell! "two" (asks "Two" "a" "b"))
  (agents-test:tell! "one" (asks "One"))
  (check-equal? '(("two") ("two")) (let* ([first (go!)] [second (go!)]) (list first second)))
  (agents-test:tell! "two" (asks "Two"))
  (check-equal? '(() ("No agent needs you")) (list (go!) (agents-test:take-messages!)))
  (agents-test:forget-all!))

(test "next passes over the current agent, and goes back to it when no other needs you"
  (let ([b (buffers:make "agent" "")])
    (agents-test:tell! "here" (agents-test:idle "Here" [questions (list (question "a"))] [buffer b]))
    (agents-test:tell! "there" (asks "There" "a"))
    (buffers:with-buffer b
      (check-equal? '("there") (go!))
      (agents-test:tell! "there" (asks "There"))
      (check-equal? '(("here") ("No other agent needs you")) (list (go!) (agents-test:take-messages!))))
    (agents-test:forget-all!)
    (buffers:kill! b)))

(test "an agent that cannot be opened is reported, and next opens the one after"
  (agents-test:tell! "broken" (asks "Broken" "a"))
  (agents-test:tell! "b" (asks "B" "a"))
  (let ([reports (test-runner:reports-during (lambda () (check-equal? '("broken" "b") (go!))))])
    (check-equal? '("cannot open") (map condition-message reports)))
  (agents-test:forget-all!))

(test "a subagent its source can open alone is opened so, else its agent is; opening it sees its failure"
  (let ([a (agents-test:tell! "a" (agents-test:idle "A" [subagents (list (cons "shown" (agents-test:idle "S" [turn (agents-test:failed)]))
                                                                      (cons "other" (agents-test:idle "T" [turn (agents-test:failed)])))]))])
    (let-values ([(s t) (apply values (agents:children a))])
      (agents:mark-seen! a)
      (check-equal? '(#t #t) (map agents:unopened-failure? (list s t)))
      (agents:open s)
      (check-equal? '(((open-subagent "a" ("shown"))) #f #t) (list (agents-test:take-done!) (agents:unopened-failure? s) (agents:unopened-failure? t)))
      (agents:open t)
      (check-equal? '(((open "a")) #f) (list (agents-test:take-done!) (agents:unopened-failure? t)))))
  (agents-test:forget-all!))

(test "a subagent opened on its own is all that is seen: not its agent's turn, which was not on the screen"
  (let* ([a (agents-test:tell! "a" (agents-test:idle "A" [turn (agents-test:finished "Over")]
                                     [subagents (list (cons "shown" (agents-test:idle "S" [turn (agents-test:finished)])))]))]
         [s (car (agents:children a))])
    (check-equal? '(#t #t) (map agents:unseen? (list a s)))
    (agents:open s)
    (check-equal? '(((open-subagent "a" ("shown"))) #t #f finished)
      (list (agents-test:take-done!) (agents:unseen? a) (agents:unseen? s) (agents:status a))))
  (agents-test:forget-all!))

(test "a subagent that asks is opened in its agent, where the question is"
  (let ([a (agents-test:tell! "a" (agents-test:idle "A"
                                    [subagents (list (cons "shown" (agents-test:idle "S" [questions (list (agents:question "q" "May I?"))])))]))])
    (agents:open (car (agents:children a)))
    (check-equal? '((open "a")) (agents-test:take-done!)))
  (agents-test:forget-all!))

(test "opening counts as looking; one of which nothing is left says how it ended and leaves"
  (let ([a (agents-test:tell! "a" (agents-test:idle "A" [turn (agents-test:finished)] [subagents (list (cons 1 (agents-test:idle "S")))]))])
    (agents:open (car (agents:children a)))
    (check-equal? '(((open "a")) idle) (list (agents-test:take-done!) (agents:status a))))
  (let ([a (agents-test:tell! "nothing left" (agents-test:working "B"))])
    (agents:gone! agents-test:source "nothing left" (agents-test:failed "exited with code 1"))
    (agents:open a)
    (check-equal? '("B: Failed: exited with code 1") (agents-test:take-messages!))
    (check-equal? #f (agents-test:agent "nothing left")))
  (agents-test:forget-all!))

(test "stop stops a turn, and refuses an idle agent and one whose source cannot"
  (let ([a (agents-test:tell! "a" (agents-test:working "A"))])
    (check (agents:stoppable? a))
    (agents:stop a)
    (check-equal? '((stop "a")) (agents-test:take-done!))
    (agents-test:tell! "a" (agents-test:idle "A"))
    (check-equal? '(#f "A is not working") (list (agents:stoppable? a) (message-of (lambda () (agents:stop a)))))
    (agents-test:tell! "a" (agents-test:idle "A" [subagents (list (cons 1 (agents-test:working "S")))]))
    (check-equal? '(working #f "A does not work itself, and Tuna cannot stop its subagents")
      (list (agents:status a) (agents:stoppable? a) (message-of (lambda () (agents:stop a))))))
  (agents-test:forget-all!))

(test "an agent its source says it cannot stop or end now is offered for neither, and the commands still ask the source, which says why"
  (let ([a (agents-test:tell! "a" (agents-test:working "A" [stoppable? #f] [endable? #f]))])
    (check-equal? '(#f #f) (list (agents:stoppable? a) (agents:endable? a)))
    (agents:stop a)
    (check-equal? '((stop "a")) (agents-test:take-done!))
    (agents-test:tell! "a" (agents-test:working "A"))
    (check-equal? '(#t #t) (list (agents:stoppable? a) (agents:endable? a))))
  (agents-test:forget-all!))

(test "end asks first while the agent works or waits, and does nothing on no; an idle one ends unasked"
  (options:with ([ask:y-or-n-reader (answering #f)])
    (let ([a (agents-test:tell! "a" (agents-test:working "A"))])
      (agents:end a)
      (agents-test:tell! "a" (asks "A" "go"))
      (agents:end a)
      (check-equal? '("A is working; end it? " "A waits for you; end it? ") (take-asked!))
      (check-equal? '() (agents-test:take-done!))
      (agents-test:tell! "a" (agents-test:idle "A"))
      (agents:end a)
      (check-equal? '(() ((end "a")) ()) (list (take-asked!) (agents-test:take-done!) (agents:all)))
      (check-equal? '("A has ended" ()) (let ([said (message-of (lambda () (agents:end a)))]) (list said (agents-test:take-done!)))))))

(test "rename, set-aside and end say that an agent that has left has ended, before anything is asked, and tell of no change"
  (let* ([a (agents-test:tell! "a" (agents-test:working "A"))] [asked? #f] [here (lambda () a)])
    (agents-test:tell! "a" (agents-test:idle "A" [turn (agents-test:finished)]))
    (agents:mark-seen! a)
    (agents:gone! agents-test:source "a")
    (agents-test:take-statuses!)
    (hooks:add! agents:finders here)
    (options:with ([ask:line-reader (lambda (question . more) (set! asked? #t) "New")])
      (check-equal? '("A has ended" "A has ended" "A has ended")
        (map cadr (test-runner:shown-reports-during (lambda () (for-each commands:run (list agents:rename agents:set-aside agents:end)))))))
    (check-equal? '(#f "A" ()) (list asked? (agents:title a) (agents-test:take-statuses!)))
    (hooks:remove! agents:finders here)))

(test "an agent that ends while the question whether to end it is open leaves without its source being asked"
  (let ([a (agents-test:tell! "a" (agents-test:working "A"))])
    (options:with ([ask:y-or-n-reader (lambda (question) (agents:gone! agents-test:source "a" (agents-test:failed)) #t)])
      (agents:end a))
    (check-equal? '(() ()) (list (agents-test:take-done!) (agents:all)))))

(test "an agent its source fails to end stays, and a later failure of it is news"
  (let ([a (agents-test:tell! "broken" (agents-test:idle "A"))])
    (check-equal? "cannot end" (message-of (lambda () (agents:end a))))
    (agents:gone! agents-test:source "broken" (agents-test:failed))
    (check-equal? '(failed) (map agents:status (agents:all))))
  (agents-test:forget-all!))

(define (end-in-task! a)
  (let ([t (spawn-task (lambda (restore) (agents:end a)))])
    (test-runner:wait-until agents-test:ending?)
    t))

(test "a source may pause while it ends an agent, whose end is no news meanwhile"
  (let* ([a (agents-test:tell! "pauses" (agents-test:idle "A"))] [t (end-in-task! a)])
    (agents-test:take-statuses!)
    (agents:gone! agents-test:source "pauses" (agents-test:failed))
    (check-equal? '(() (("A" idle #f)) #f) (list (agents:all) (agents-test:take-statuses!) (agents:needs-you? a)))
    (agents-test:go-on!)
    (test-runner:join t))
  (agents-test:forget-all!))

(test "an end cancelled half way leaves the agent's later failure news"
  (let* ([a (agents-test:tell! "pauses" (agents-test:idle "A"))] [t (end-in-task! a)])
    (cancel-task t 'quit)
    (join-task t)
    (agents:gone! agents-test:source "pauses" (agents-test:failed))
    (check-equal? '(failed) (map agents:status (agents:all))))
  (agents-test:forget-all!))

(test "one that has ended leaves with end"
  (agents-test:tell! "a" (agents-test:working "A"))
  (agents:gone! agents-test:source "a" (agents-test:failed))
  (agents:end (agents-test:agent "a"))
  (check-equal? '(() ()) (list (agents-test:take-done!) (agents:all))))

(test "set-aside counts an end as seen and marks it again; it refuses an agent with neither"
  (let ([a (agents-test:tell! "a" (agents-test:idle "A" [turn (agents-test:finished)]))])
    (let* ([before (agents:status a)] [once (begin (agents:set-aside a) (agents:status a))] [twice (begin (agents:set-aside a) (agents:status a))])
      (check-equal? '(finished idle finished) (list before once twice)))
    (agents-test:tell! "b" (agents-test:idle "B" [turn (agents-test:cancelled)]))
    (check-equal? "B asks nothing and has finished nothing" (message-of (lambda () (agents:set-aside (agents-test:agent "b"))))))
  (agents-test:forget-all!))

(test "answer asks with the whole question and its answers and gives the value chosen, a subagent's through its agent"
  (let ([a (agents-test:tell! "a" (asks "A" "go"))])
    (options:with ([ask:multiple-choice-reader (lambda (text options) (set! asked (list text (map ask:option-label options))) (ask:option-value (cadr options)))])
      (agents:answer a)
      (check-equal? '(("A asks: May I go? " ("Yes" "No")) ((answer "a" "go" #f))) (list asked (agents-test:take-done!)))
      (agents-test:tell! "a" (agents-test:idle "A" [subagents (list (cons 1 (asks "S" "write")))]))
      (agents:answer (car (agents:children a)))
      (check-equal? '("S asks: May I write? " ((answer "a" "write" #f))) (list (car asked) (agents-test:take-done!))))
    (set! asked '())
    (agents-test:tell! "a" (agents-test:idle "A" [questions (list (agents:question "field" "Which name?"))]))
    (agents:answer a)
    (check-equal? '((open "a")) (agents-test:take-done!))
    (agents-test:tell! "a" (agents-test:idle "A" [questions (list (agents:sign-in 1 "with the browser"))]))
    (check-equal? "Needs you to sign in: with the browser" (agents:description a))
    (agents-test:tell! "a" (agents-test:idle "A"))
    (check-equal? "A asks nothing" (message-of (lambda () (agents:answer a)))))
  (agents-test:forget-all!))

(test "a name you give stays whatever the program calls it, and an empty one gives the program's title back"
  (let ([a (agents-test:tell! "a" (agents-test:idle "Old"))])
    (agents:rename a "Mine")
    (agents-test:tell! "a" (agents-test:idle "New"))
    (check-equal? '("Mine" "New") (list (agents:title a) (agents:program-title a)))
    (agents:rename a "")
    (check-equal? "New" (agents:title a)))
  (agents-test:forget-all!))

(test "a command acts on the agent the first finder gives, else on the current buffer's; a finder that raises is reported"
  (let ([b (buffers:make "agent" "")] [failing (lambda () (error 'finder "no row"))])
    (check-equal? "No agent here" (message-of agents:here))
    (agents-test:tell! "a" (agents-test:idle "A" [buffer b]))
    (agents-test:tell! "row" (agents-test:idle "Row"))
    (buffers:with-buffer b
      (check-equal? "A" (agents:title (agents:here)))
      (hooks:add! agents:finders failing)
      (check-equal? 1 (length (test-runner:reports-during (lambda () (check-equal? "A" (agents:title (agents:here)))))))
      (hooks:remove! agents:finders failing)
      (let ([row (lambda () (agents-test:agent "row"))])
        (hooks:add! agents:finders row)
        (check-equal? "Row" (agents:title (agents:here)))
        (hooks:remove! agents:finders row)))
    (check (eq? b (agents:buffer (agents-test:agent "a"))))
    (buffers:kill! b)
    (check-equal? #f (agents:buffer (agents-test:agent "a"))))
  (agents-test:forget-all!))

(test "an agent with no buffer is listed and opened like any other"
  (let ([a (agents-test:tell! "a" (asks "A" "go"))])
    (check-equal? '(#f ()) (list (agents:buffer a) (agents:in-buffer (buffers:make "none" ""))))
    (check-equal? '("a") (go!)))
  (agents-test:forget-all!))

(test "start offers what every starter offers, and starts the one chosen in the folder; a starter that raises is reported and left out"
  (let* ([started '()] [starter (lambda (name) (lambda (folder) (list (cons name (lambda () (set! started (list name folder)))))))]
         [one (starter "One")] [two (starter "Two")] [failing (lambda (folder) (error 'starter "no program"))])
    (check-equal? "No plugin that starts agents is loaded" (message-of (lambda () (agents:start "/src/"))))
    (hooks:add! agents:starters one)
    (agents:start "/src/")
    (check-equal? '("One" "/src/") started)
    (hooks:add! agents:starters failing)
    (hooks:add! agents:starters two)
    (options:with ([ask:choice-reader (lambda (question choices) (set! asked (list question (map car choices))) (cdr (cadr choices)))])
      (check-equal? 1 (length (test-runner:reports-during (lambda () (agents:start "/src/"))))))
    (check-equal? '(("Start in /src/: " ("One" "Two")) ("Two" "/src/")) (list asked started))
    (for-each (lambda (entry) (hooks:remove! agents:starters entry)) (list one two failing))))

(test "what a source tells is checked, naming the clause"
  (define (refused thunk) (guard (c [(assertion-violation? c) (condition-message c)]) (thunk) #f))
  (check-equal? '("the wrong kind of value for the folder clause" "the wrong kind of value for the activity clause"
                  "the wrong kind of value for the subagents clause" "a key is #f or not plain data" "not a time-utc time" "not an agents:outcome")
    (list (refused (lambda () (agents:facts [program "P"] [folder "src"] [activity (agents:activity idle)])))
          (refused (lambda () (agents:facts [program "P"] [folder "/src"] [activity 'busy])))
          (refused (lambda ()
                     (let ([s (cons 1 (agents-test:idle "S"))])
                       (agents-test:idle "A" [subagents (list s s)]))))
          (refused (lambda () (agents:tell! agents-test:source #f (agents-test:idle "A"))))
          (refused (lambda () (agents:turn (agents:outcome finished) (current-time 'time-monotonic))))
          (refused (lambda () (agents:turn 'stopped (agents-test:next-end!)))))))

(test "a new key keeps the agent and changes its id"
  (let ([a (agents-test:tell! "starting" (asks "A" "go"))])
    (agents:rekey! agents-test:source "starting" "session")
    (check-equal? '(#f #t "session") (list (agents-test:agent "starting") (eq? a (agents-test:agent "session")) (cadr (agents:id a)))))
  (agents-test:forget-all!))

(test "M-x offers the commands on an agent only where a finder finds one"
  (define (offered)
    (map (lambda (command) (modes:command-for-view? command (layout:selected-view))) (list agents:stop agents:rename agents:next)))
  (define a (agents-test:tell! "one" (agents-test:idle "One")))
  (define (finder) a)
  (check-equal? '(#f #f #t) (offered))
  (hooks:add! agents:finders finder)
  (check-equal? '(#t #t #t) (offered))
  (hooks:remove! agents:finders finder)
  (agents-test:forget-all!))
