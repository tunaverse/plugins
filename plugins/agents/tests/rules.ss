#!tuna
(import (tuna) (test) (agents) (ask) (hooks) (options) (agents-test))

(define (status a) (agents:status a))

(define (question id) (agents:question id (string-append "May I " id "?") agents-test:yes-or-no))

(define (names agents) (map agents:title agents))

(test "the status is worked out from the facts: a question comes before a failure, a failure before work below it, work before a notification, that before an end"
  (let* ([notified (lambda () (agents:notification (agents-test:next-end!)))]
         [status-of (lambda (f)
                      (let ([s (status (agents-test:tell! "a" f))])
                        (agents-test:forget-all!)
                        s))])
    (check-equal? '(waiting failed working working notified finished idle)
      (list
        (status-of (agents-test:idle "A" [questions (list (question "go"))] [turn (agents-test:failed)]))
        (status-of (agents-test:idle "A" [turn (agents-test:failed)] [subagents (list (cons 1 (agents-test:working "S")))]))
        (status-of (agents-test:working "A" [turn (agents-test:failed)]))
        (status-of (agents-test:idle "A" [notification (notified)] [turn (agents-test:finished)]
                                         [subagents (list (cons 1 (agents-test:working "S")))]))
        (status-of (agents-test:idle "A" [notification (notified)] [turn (agents-test:finished)]))
        (status-of (agents-test:idle "A" [turn (agents-test:finished)]))
        (status-of (agents-test:idle "A" [turn (agents-test:cancelled)]))))))

(test "starting and unknown never replace what was known: the status shows them, status-changed does not run, and title, turn, questions and what was set aside come back with the next word"
  (let ([a (agents-test:tell! "a" (agents-test:idle "Parser" [questions (list (question "go"))]))])
    (agents:set-aside a)
    (agents-test:take-statuses!)
    (for-each
      (lambda (activity)
        (agents-test:tell! "a" (agents:facts [program "Fake"] [folder agents-test:home] [activity activity]))
        (check-equal? (list activity #f "Parser") (list (status a) (agents:needs-you? a) (agents:title a))))
      (list (agents:activity starting) (agents:activity unknown)))
    (agents-test:tell! "a" (agents-test:idle #f [questions (list (question "go"))]))
    (check-equal? '(waiting #t "Parser" ()) (list (status a) (agents:aside? a) (agents:title a) (agents-test:take-statuses!)))
    (agents-test:forget-all!)))

(test "the subagents told with one that is unknown are taken, so work below it that ended keeps nothing working"
  (let* ([below (lambda (f) (agents-test:idle "A" [subagents (list (cons 1 (agents-test:facts "S" [activity (agents:activity unknown)] [subagents (list (cons 2 f))])))]))]
         [a (agents-test:tell! "a" (below (agents-test:working "T")))] [s (car (agents:children a))])
    (check-equal? '(working working working) (map status (list a s (car (agents:children s)))))
    (agents-test:tell! "a" (below (agents-test:idle "T" [questions (list (question "go"))])))
    (check-equal? '(waiting waiting) (map status (list a s)))
    (agents-test:tell! "a" (below (agents-test:idle "T" [turn (agents-test:finished "Done")])))
    (check-equal? '(finished "1 subagent finished: T") (list (status a) (agents:description a)))
    (agents:mark-seen! a)
    (check-equal? '(idle unknown) (map status (list a s))))
  (agents-test:forget-all!))

(test "a subagent that turns unknown neither keeps its agent working nor makes it finished; the agent's own end counts"
  (let* ([below (lambda (f) (list (cons 1 f)))]
         [unknown (agents-test:facts "S" [activity (agents:activity unknown)])]
         [a (agents-test:tell! "a" (agents-test:idle "A" [subagents (below (agents-test:working "S"))]))])
    (check-equal? 'working (status a))
    (agents-test:tell! "a" (agents-test:idle "A" [subagents (below unknown)]))
    (check-equal? '(idle "Idle" unknown) (list (status a) (agents:description a) (status (car (agents:children a)))))
    (for-each
      (lambda (turn)
        (agents-test:tell! "a" (agents-test:idle "A" [subagents (below (agents-test:idle "S" [turn turn]))]))
        (check-equal? 'finished (status a))
        (agents-test:tell! "a" (agents-test:idle "A" [subagents (below unknown)]))
        (check-equal? '(idle "Idle") (list (status a) (agents:description a))))
      (list (agents-test:finished "Done") (agents-test:failed "No key")))
    (agents-test:tell! "a" (agents-test:idle "A" [turn (agents-test:finished "Over")] [subagents (below unknown)]))
    (check-equal? '(finished "Finished: Over") (list (status a) (agents:description a))))
  (agents-test:forget-all!))

(test "an agent first heard of as starting is told of once it says more"
  (agents-test:tell! "a" (agents-test:facts "A" [activity (agents:activity starting)]))
  (check-equal? '() (agents-test:take-statuses!))
  (agents-test:tell! "a" (agents-test:idle "A"))
  (check-equal? '(("A" #f idle)) (agents-test:take-statuses!))
  (agents-test:forget-all!))

(test "a turn is news when it ended after the agent started and after the last look, whatever came between two words"
  (let* ([old (agents:turn (agents:outcome finished) (agents-test:time (- (agents-test:now) 60000)) "Long ago")]
         [a (agents-test:tell! "a" (agents-test:idle "A" [turn old]))])
    (check-equal? '(idle "Idle: Long ago") (list (status a) (agents:description a)))
    (let* ([first (agents-test:finished "One")] [second (agents-test:finished "Two")])
      (agents-test:tell! "a" (agents-test:idle "A" [turn first]))
      (check-equal? 'finished (status a))
      (agents:mark-seen! a)
      (agents-test:tell! "a" (agents-test:idle "A" [turn second]))
      (check-equal? '(finished "Finished: Two") (list (status a) (agents:description a)))
      (agents:mark-seen! a)
      (agents-test:tell! "a" (agents-test:idle "A" [turn first]))
      (check-equal? '(idle "Idle: One") (list (status a) (agents:description a)))
      (agents-test:tell! "a" (agents-test:idle "A"))
      (check-equal? "Idle: One" (agents:description a))))
  (agents-test:forget-all!))

(test "a turn that fails in the millisecond its agent started is news"
  (let* ([at (agents-test:next-end!)]
         [a (agents-test:tell! "a"
              (agents:facts [program "Fake"] [folder "/"] [activity (agents:activity idle)] [started at]
                [turn (agents:turn (agents:outcome failed) at "No key")]))])
    (check-equal? '("Failed: No key" #t) (list (agents:description a) (agents:needs-you? a)))
    (agents-test:forget-all!)))

(test "looking at an agent ends the news of all below it, failures too, and a gone subagent that failed stays until it is opened; a subagent says how it ended however often it was seen"
  (let ([a (agents-test:tell! "a"
             (agents-test:idle "A" [turn (agents-test:finished)]
               [subagents (list (cons 1 (agents-test:idle "S" [turn (agents-test:failed)]
                                          [subagents (list (cons 2 (agents-test:idle "T" [turn (agents-test:finished)])))])))]))])
    (let* ([s (car (agents:children a))] [t (car (agents:children s))])
      (check-equal? '(finished failed finished) (map status (list a s t)))
      (check-equal? "Finished, 1 subagent failed" (agents:status-text a))
      (agents:mark-seen! a)
      (check-equal? '((idle failed finished) "Finished" #f #t)
        (list (map status (list a s t)) (agents:status-text t) (agents:unseen? s) (agents:unopened-failure? s)))
      (agents-test:tell! "a" (agents-test:idle "A" [turn (agents-test:finished)]))
      (agents:mark-seen! a)
      (check-equal? (list 'idle (list s)) (list (status a) (agents:children a)))
      (agents:mark-seen! s)
      (check-equal? '(#f ()) (list (agents:unopened-failure? s) (agents:children a)))))
  (agents-test:forget-all!))

(test "each question has its own time: setting aside and looking cover the questions there were, never a later one, and each new one is told of"
  (let* ([a (agents-test:tell! "a" (agents-test:idle "A" [questions (list (question "one"))]))]
         [b (agents-test:tell! "b" (agents-test:idle "B" [questions (list (question "x"))]))])
    (check-equal? '("A" "B") (names (agents:that-need-you)))
    (agents:set-aside a)
    (check-equal? '(#t #f ("B")) (list (agents:aside? a) (agents:needs-you? a) (names (agents:that-need-you))))
    (agents-test:take-statuses!)
    (agents-test:tell! "a" (agents-test:idle "A" [questions (list (question "one") (question "two"))]))
    (check-equal? '(#f #t ("B" "A") (("A" waiting waiting))) 
      (list (agents:aside? a) (agents:needs-you? a) (names (agents:that-need-you)) (agents-test:take-statuses!)))
    (check-equal? "Asks (1 of 2): May I two?" (agents:description a))
    (check-equal? '("one" "two") (map agents:question-id (agents:questions a)))
    (agents-test:tell! "a" (agents-test:idle "A" [questions (list (question "one"))]))
    (check-equal? '(#t ()) (list (agents:aside? a) (agents-test:take-statuses!)))
    (agents:set-aside a)
    (check-equal? '(#f #t) (list (agents:aside? a) (agents:needs-you? a))))
  (agents-test:forget-all!))

(test "questions that come together are told of once, and stand in the order told, a subagent's after its agent's"
  (let* ([asks (lambda (name . ids) (agents-test:idle name [questions (map question ids)]))]
         [a (agents-test:tell! "a"
              (agents-test:idle "A" [questions (list (question "1") (question "2"))]
                [subagents (list (cons 1 (asks "S" "3" "4")) (cons 2 (asks "T" "5")))]))])
    (check-equal? '(("1" "2" "3" "4" "5") (("A" #f waiting)))
      (list (map agents:question-id (agents:questions a)) (agents-test:take-statuses!))))
  (agents-test:forget-all!))

(test "a question answered elsewhere leaves; the same facts told again change nothing"
  (let ([a (agents-test:tell! "a" (agents-test:idle "A" [questions (list (question "one"))]))] [changes 0])
    (define (count! a) (set! changes (+ changes 1)))
    (hooks:add! agents:changed count!)
    (agents-test:tell! "a" (agents-test:idle "A" [questions (list (agents:question "one" "May I one?" (list (ask:option "y" "Yes" 1))))]))
    (check-equal? 0 changes)
    (agents-test:tell! "a" (agents-test:idle "A"))
    (hooks:remove! agents:changed count!)
    (check-equal? '(1 idle ()) (list changes (status a) (agents:that-need-you))))
  (agents-test:forget-all!))

(test "one that has gone stays while it or a subagent has an end you have not seen, and leaves when you look"
  (let ([a (agents-test:tell! "a" (agents-test:working "A"))])
    (agents:gone! agents-test:source "a" (agents-test:failed "exited with code 137"))
    (check-equal? '(#t failed #t "Failed: exited with code 137")
      (list (agents:gone? a) (status a) (agents:needs-you? a) (agents:description a)))
    (agents-test:take-statuses!)
    (agents:mark-seen! a)
    (check-equal? '(() (("A" failed #f)) "Ended: exited with code 137" #f)
      (list (agents:all) (agents-test:take-statuses!) (agents:description a) (agents:needs-you? a))))
  (let ([a (agents-test:tell! "a" (agents-test:idle "A" [subagents (list (cons 1 (agents-test:idle "S" [turn (agents-test:finished)])))]))])
    (agents:gone! agents-test:source "a")
    (check-equal? '(("A") "1 subagent finished: S") (list (names (agents:all)) (agents:description a)))
    (agents:mark-seen! a)
    (check-equal? '() (agents:all)))
  (agents-test:tell! "a" (agents-test:idle "A" [questions (list (question "one"))]))
  (agents:gone! agents-test:source "a")
  (agents:gone! agents-test:source "never heard of")
  (check-equal? '() (agents:all)))

(test "one you ended yourself goes at once, though it asked, worked or had finished"
  (options:with ([ask:y-or-n-reader (lambda (question) #t)])
    (for-each
      (lambda (f)
        (agents:end (agents-test:tell! "a" f))
        (check-equal? '() (agents:all)))
      (list (agents-test:idle "A" [questions (list (question "go"))])
            (agents-test:working "A" [turn (agents-test:failed)])
            (agents-test:idle "A" [turn (agents-test:finished)]))))
  (agents-test:forget-all!))

(test "so does one that says more before it is gone, though it then fails"
  (options:with ([ask:y-or-n-reader (lambda (question) #t)])
    (let ([a (agents-test:tell! "slow" (agents-test:working "A"))])
      (agents:end a)
      (agents-test:tell! "slow" (agents-test:working "A" [doing "Cleaning up"]))
      (agents:gone! agents-test:source "slow" (agents-test:failed "exited with code 1"))
      (check-equal? '() (agents:all))))
  (agents-test:forget-all!))

(test "an agent told of as starting alone goes as it came, without a word"
  (agents-test:tell! "a" (agents-test:facts "A" [activity (agents:activity starting)]))
  (agents:gone! agents-test:source "a")
  (check-equal? '(() ()) (list (agents:all) (agents-test:take-statuses!))))

(test "a second end or notification while the first is unseen is told of, once; a cancelled turn and an older one are not"
  (let* ([a (agents-test:tell! "a" (agents-test:idle "A" [turn (agents-test:finished "One")]))] [two (agents-test:finished "Two")]
         [old (agents:turn (agents:outcome failed) agents-test:started)])
    (define (told f)
      (agents-test:take-statuses!)
      (agents-test:tell! "a" f)
      (map cdr (agents-test:take-statuses!)))
    (check-equal? '((finished finished)) (told (agents-test:idle "A" [turn two])))
    (check-equal? "Finished: Two" (agents:description a))
    (check-equal? '() (told (agents-test:idle "A" [turn two] [doing "x"])))
    (check-equal? '((finished failed)) (told (agents-test:idle "A" [turn (agents-test:failed)])))
    (check-equal? '((failed failed)) (told (agents-test:idle "A" [turn (agents-test:failed)])))
    (check-equal? '((failed idle)) (told (agents-test:idle "A" [turn (agents-test:cancelled)])))
    (agents:mark-seen! a)
    (check-equal? '() (told (agents-test:idle "A" [turn old])))
    (check-equal? '((idle notified)) (told (agents-test:idle "A" [notification (agents:notification (agents-test:next-end!))])))
    (check-equal? '((notified notified)) (told (agents-test:idle "A" [notification (agents:notification (agents-test:next-end!))]))))
  (agents-test:forget-all!))

(test "the guide's notification entry tells of what needs you or finished, and not of an agent you ended"
  (let ([notified '()])
    (define (notify! id title text) (set! notified (append notified (list (string-append title ": " text)))))
    (define (entry agent old new)
      (when (and new (or (agents:needs-you? agent) (eq? new (agents:status-name finished))))
        (notify! (agents:id agent) (agents:title agent) (agents:description agent))))
    (hooks:add! agents:status-changed entry)
    (options:with ([ask:y-or-n-reader (lambda (question) #t)])
      (let ([a (agents-test:tell! "slow" (agents-test:working "A"))])
        (agents:end a)
        (agents:gone! agents-test:source "slow" (agents-test:failed "exited with code 137"))
        (check-equal? #f (agents:needs-you? a))))
    (check-equal? '() notified)
    (agents-test:tell! "b" (agents-test:working "B" [subagents (list (cons 1 (agents-test:idle "S" [turn (agents-test:failed)])))]))
    (agents-test:tell! "b" (agents-test:idle "B" [questions (list (question "one"))]))
    (agents-test:tell! "b" (agents-test:idle "B" [questions (list (question "one") (question "two"))]))
    (agents-test:tell! "b" (agents-test:idle "B" [turn (agents-test:finished "Done")]))
    (agents:gone! agents-test:source "b" (agents-test:failed "exited with code 1"))
    (hooks:remove! agents:status-changed entry)
    (check-equal? '("B: Asks: May I one?" "B: Asks (1 of 2): May I one?" "B: Finished, 1 subagent failed: Done" "B: Failed: exited with code 1") notified))
  (agents-test:forget-all!))

(test "a subagent acts through its agent: only the agent is counted and told of"
  (let* ([below (lambda clauses (list (cons 1 (car clauses))))]
         [a (agents-test:tell! "a" (agents-test:working "A" [subagents (below (agents-test:working "S"))]))]
         [s (car (agents:children a))])
    (check-equal? '(("A" #f working)) (agents-test:take-statuses!))
    (check (eq? s (agents:find (agents:id s))))
    (check (eq? a (agents:parent s)))
    (agents-test:tell! "a" (agents-test:idle "A" [turn (agents-test:finished)] [subagents (below (agents-test:working "S"))]))
    (check-equal? '(working "1 subagent working" ()) (list (status a) (agents:description a) (agents-test:take-statuses!)))
    (agents-test:tell! "a" (agents-test:idle "A" [subagents (below (agents-test:idle "S" [questions (list (question "one"))]))]))
    (check-equal? '("S asks: May I one?" "Asks: May I one?" #t #f (("A" working waiting)))
      (list (agents:description a) (agents:description s) (agents:needs-you? a) (agents:needs-you? s) (agents-test:take-statuses!)))
    (agents-test:tell! "a" (agents-test:idle "A" [subagents (below (agents-test:idle "S" [turn (agents-test:failed "No network")]))]))
    (check-equal? '("Finished, 1 subagent failed" #f ("A") () failed)
      (list (agents:description a) (agents:needs-you? a) (names (agents:that-finished)) (agents:that-need-you) (status s)))
    (check-raises error? (agents:stop s))
    (check-raises error? (agents:end s))
    (check-equal? '(#f #f) (list (agents:stoppable? s) (agents:endable? s))))
  (agents-test:forget-all!))

(test "a subagent that ran others is not counted beside them"
  (let* ([below (lambda (one two) (list (cons 1 (agents-test:working "S" [subagents (list (cons 2 one) (cons 3 two))]))))]
         [a (agents-test:tell! "a" (agents-test:idle "A" [subagents (below (agents-test:working "T") (agents-test:working "U"))]))])
    (check-equal? "2 subagents working" (agents:description a))
    (agents-test:tell! "a"
      (agents-test:idle "A" [subagents (list (cons 1 (agents-test:idle "S" [turn (agents-test:failed)]
                                                       [subagents (list (cons 2 (agents-test:idle "T" [turn (agents-test:failed)])))])))]))
    (check-equal? "1 subagent failed: T" (agents:description a)))
  (agents-test:forget-all!))

(test "a second subagent's question makes its agent need you again, though the first was set aside"
  (let* ([asks (lambda (name . ids) (agents-test:idle name [questions (map question ids)]))]
         [a (agents-test:tell! "a" (agents-test:working "A" [subagents (list (cons 1 (asks "S" "one")) (cons 2 (asks "T")))]))])
    (agents:set-aside a)
    (agents-test:take-statuses!)
    (agents-test:tell! "a" (agents-test:working "A" [subagents (list (cons 1 (asks "S" "one")) (cons 2 (asks "T" "one")))]))
    (check-equal? '("T asks (1 of 2): May I one?" #t (("A" waiting waiting)))
      (list (agents:description a) (agents:needs-you? a) (agents-test:take-statuses!))))
  (agents-test:forget-all!))

(test "a subagent left out has gone: it stays with an end you have not seen or a failure you have not opened, else it leaves"
  (let ([a (agents-test:tell! "a"
             (agents-test:working "A" [subagents (list (cons 1 (agents-test:working "S")) (cons 2 (agents-test:idle "T" [turn (agents-test:failed)])))]))])
    (agents-test:tell! "a" (agents-test:idle "A" [turn (agents-test:finished "Done")]))
    (check-equal? '(("T") "Finished, 1 subagent failed: Done") (list (names (agents:children a)) (agents:description a)))
    (agents:mark-seen! a)
    (check-equal? '(("T") "Idle: Done") (list (names (agents:children a)) (agents:description a)))
    (agents:mark-seen! (car (agents:children a)))
    (check-equal? '(() "Idle: Done") (list (agents:children a) (agents:description a))))
  (agents-test:forget-all!))

(test "the folder an agent started in is its own for good"
  (let ([a (agents-test:tell! "a" (agents:facts [program "Fake"] [folder "/no/such"] [activity (agents:activity idle)]))])
    (agents-test:tell! "a" (agents:facts [program "Fake"] [folder "/elsewhere/"] [activity (agents:activity working)]))
    (check-equal? '("/no/such/" "/no/such/" "such" #f)
      (list (agents:folder a) (agents:project a) (agents:project-name (agents:project a)) (agents:worktree a))))
  (agents-test:forget-all!))

(test "text from a program becomes one line of at most 300 characters, without control characters or direction overrides"
  (define (title-of text)
    (let ([title (agents:title (agents-test:tell! "a" (agents-test:idle text)))])
      (agents-test:forget-all!)
      title))
  (check-equal? "a b c" (title-of " \n a\x1b;b\tc \n"))
  (check-equal? '("a" "a" "a" "a") (map title-of '("a\nb" "a\r\nb" "a\x85;b" "a\x2028;b")))
  (check-equal? "rm txt.exe" (title-of "rm \x202E;txt\x2066;.exe\x2069;"))
  (check-equal? "\x200F;a\x200E;b\x61C;" (title-of "\x200F;a\x200E;b\x61C;"))
  (check-equal? (make-string 300 #\x) (title-of (make-string 300 #\x)))
  (check-equal? (string-append (make-string 299 #\x) "…") (title-of (make-string 301 #\x)))
  (check-equal? "Fake" (title-of " \x202E;\n"))
  (let ([a (agents-test:tell! "a"
             (agents-test:working "A" [doing "one\ntwo"] [questions (list (agents:question 1 "is\nthis\x85;so" '()))]
               [turn (agents-test:finished "\nx\x7f;y\nz")] [notification (agents:notification (agents-test:next-end!) "p\x9f;q")]))])
    (check-equal? "Asks: is this so" (agents:description a))
    (agents-test:tell! "a" (agents-test:working "A" [doing "one\ntwo"]))
    (check-equal? "Working: one" (agents:description a))
    (agents-test:tell! "a" (agents-test:idle "A"))
    (check-equal? "Notified you: p q" (agents:description a))
    (agents:rename a "my\tname")
    (agents:mark-seen! a)
    (check-equal? '("my name" "Idle: x y") (list (agents:title a) (agents:description a))))
  (agents-test:forget-all!))

(test "a question keeps its answers only when its text and theirs are shown whole and unchanged"
  (define (answers text . labels)
    (length (agents:question-answers (agents:question 1 text (map (lambda (l) (ask:option (string (string-ref l 0)) l l)) labels)))))
  (check-equal? '(2 0 0 0 0 0)
    (list (answers "Allow rm? " "Yes" "No") (answers "rm a\nrm b" "Yes" "No") (answers (make-string 301 #\x) "Yes" "No")
          (answers "Allow?" "Yes" "N\x202E;o") (answers "" "Yes" "No") (answers "Allow \x202E;mr?" "Yes" "No"))))

(test "a source is known by its name, so one defined again keeps its agents"
  (let ([a (agents-test:tell! "a" (agents-test:idle "A"))])
    (eval-in-module '(agents:define-source source (open (lambda (key) (note! (list 'again key)) #t))) '(agents-test))
    (agents:open a)
    (check-equal? '((again "a")) (agents-test:take-done!))
    (check-equal? #f (agents:endable? a))
    (check (eq? a (agents-test:agent "a"))))
  (agents-test:forget-all!))
