#!tuna
(import (tuna) (test) (test-runner) (test-user) (agents) (agents-test) (ask) (options) (hooks) (buffers) (views) (layout) (layout-split) (transient) (ui) (modes) (tables)
        (status-line) (minibuffer) (completion) (completion-list) (agent-picker) (which-key) (agent-list) (agent-list-test))

(define shop agent-list-test:shop)
(define api agent-list-test:api)
(define rows agent-list-test:rows)
(define at agent-list-test:at)
(define go! agent-list-test:go!)
(define press! agent-list-test:press!)
(define list! agent-list-test:list!)
(define desk! agent-list-test:desk!)
(define click! agent-list-test:click!)
(define part agent-list-test:part)
(define take-done! agent-list-test:take-done!)

(agent-list-test:make-projects!)

(define (shown) (buffers:name (views:buffer (agent-list-test:user))))
(define (in-list?) (eq? (layout:selected-view) (agent-list-test:view)))
(define (windows)
  (length (filter (lambda (view) (let ([atom (layout:view-node view)]) (not (or (layout:locked? atom) (layout:dedicated? (layout:region-of atom))))))
                  (layout:views))))

(define (start!)
  (agent-list-test:forget-all!)
  (layout:select! (agent-list-test:user))
  (layout:reset-layout)
  (agent-list-test:asks "A" api "one")
  (agent-list-test:working "B" shop)
  (agent-list-test:idle "C" shop)
  (desk!)
  (list!)
  (take-done!))

(test "RET opens the row's agent in your window and selects it; a click does too, and C-x w a goes back"
  (start!)
  (go! "C")
  (press! "RET")
  (check-equal? '("C" #f 1) (list (shown) (in-list?) (windows)))
  (click! (part "B" "agent-list-title"))
  (check-equal? '("B" #f) (list (shown) (in-list?)))
  (list!)
  (check (in-list?)))

(test "with two windows RET opens it in the one you used last"
  (start!)
  (layout:select! (agent-list-test:user))
  (press! "C-x 3")
  (let ([right (layout:selected-view)])
    (list!)
    (go! "C")
    (press! "SPC")
    (check-equal? "C" (buffers:name (views:buffer right)))
    (press! "RET")
    (check (eq? right (layout:selected-view)))
    (check-equal? "C" (buffers:name (views:buffer right)))
    (press! "C-x 0")))

(test "o opens it in another window and keeps yours"
  (start!)
  (go! "C")
  (press! "o")
  (check-equal? '("C" 2 #t) (list (buffers:name (views:buffer (layout:selected-view))) (windows) (and (layout:find-view agent-list-test:desk) #t))))

(define (previewing?) (views:previewing? (agent-list-test:user)))

(test "SPC previews in your window and stays; n and p preview the next; SPC, C-g and leaving the list put back what you had, and nothing counts as seen"
  (start!)
  (agent-list-test:idle "C" shop [turn (agents-test:finished)])
  (go! "B")
  (press! "SPC")
  (check-equal? '("B" #t #t) (list (shown) (in-list?) (previewing?)))
  (press! "n")
  (check-equal? '("C" "C" finished) (list (at) (shown) (agents:status (agent-list-test:agent "C"))))
  (press! "SPC")
  (check-equal? '("desk" #f) (list (shown) (previewing?)))
  (press! "SPC C-g")
  (check-equal? '("desk" #f #t) (list (shown) (previewing?) (in-list?)))
  (press! "SPC C-x o")
  (check-equal? '("desk" #f #f) (list (shown) (previewing?) (in-list?))))

(test "a choice while previewing keeps the agent, and the window's last buffer is the one you had"
  (start!)
  (go! "B")
  (press! "SPC RET")
  (check-equal? '("B" #f) (list (shown) (previewing?)))
  (check-equal? agent-list-test:desk (car (views:previous-buffers (agent-list-test:user))))
  (list!)
  (go! "C")
  (press! "SPC C-x a")
  (check-equal? '("A" #f) (list (shown) (previewing?))))

(test "a picker started while previewing previews in the window, also as you type; quit gives the list its preview back, and a choice opens"
  (start!)
  (go! "B")
  (press! "SPC C-x A")
  (test-user:type! "C")
  (test-runner:wait-for-value "C" shown)
  (test-user:settle)
  (check-equal? "C" (shown))
  (press! "C-g")
  (test-runner:wait-for-value '("B" #t #t) (lambda () (list (shown) (previewing?) (in-list?))))
  (press! "SPC")
  (check-equal? '("desk" #f) (list (shown) (previewing?)))
  (press! "SPC C-x A")
  (test-user:type! "C")
  (test-runner:wait-for-value "C" shown)
  (press! "RET")
  (test-runner:wait-for-value '("C" #f #f) (lambda () (list (shown) (previewing?) (in-list?))))
  (check-equal? agent-list-test:desk (car (views:previous-buffers (agent-list-test:user)))))

(test "an agent of which nothing is left previews nothing"
  (start!)
  (agent-list-test:gone! "B" (agents-test:failed))
  (buffers:kill! (buffers:find "B"))
  (go! "B")
  (check-equal? '((agent-list:preview "Nothing is left of B to show")) (map (lambda (r) (list (car r) (cadr r))) (test-runner:shown-reports-during (lambda () (press! "SPC")))))
  (check-equal? "desk" (shown)))

(define (with-answer answer thunk)
  (options:set! ask:multiple-choice-reader (lambda (question options) (set! asked question) (answer) #t)
                ask:y-or-n-reader (lambda (question) (set! asked question) (answer) #t))
  (thunk)
  (options:unset! ask:multiple-choice-reader ask:y-or-n-reader))

(define asked #f)

(define (wait-done expected)
  (let ([done '()])
    (test-runner:wait-for-value expected (lambda () (set! done (append done (take-done!))) done))))

(test "a answers the row's agent, though it stops asking for another reason or another agent comes while you are asked"
  (start!)
  (go! '(needs "A"))
  (with-answer
    (lambda () (agent-list-test:asks "Z" api "zero") (agent-list-test:gone! "B"))
    (lambda () (press! "a") (wait-done '((answer "A" "one" #t)))))
  (check-equal? "A asks: one? " asked))

(test "a click on a button acts on its row's agent, wherever point is, and leaves point"
  (start!)
  (go! "C")
  (with-answer void (lambda () (agent-list-test:click-button! '(needs "A") "Answer")))
  (check-equal? '(((answer "A" "one" #t)) "C") (list (take-done!) (at)))
  (agent-list-test:click-button! "B" "Stop its turn")
  (check-equal? '((stop "B")) (take-done!))
  (agent-list-test:click-button! '(needs "A") "Set aside")
  (check (agents:aside? (agent-list-test:agent "A"))))

(test "K asks before it ends an agent that works, and ends that one though rows move while you are asked"
  (start!)
  (go! "B")
  (with-answer (lambda () (agent-list-test:gone! "A") (agent-list-test:idle "Y" shop)) (lambda () (press! "K") (wait-done '((end "B")))))
  (check-equal? "B is working; end it? " asked))

(test "× ends an agent whose subagent failed without asking, and asks first while a subagent works"
  (start!)
  (set! asked #f)
  (agent-list-test:idle "C" shop [turn (agents-test:finished)] [subagents (list (cons 1 (agents-test:idle "Build" [turn (agents-test:failed)])))])
  (agent-list-test:click-button! "C" "End")
  (wait-done '((end "C")))
  (check-equal? #f asked)
  (agent-list-test:idle "D" shop
    [subagents (list (cons 1 (agents:facts [title "Build"] [program "Sub"] [folder shop] [activity (agents:activity working)])))])
  (with-answer void (lambda () (agent-list-test:click-button! "D" "End") (wait-done '((end "D")))))
  (check-equal? "D is working; end it? " asked))

(test "a click on a row's mark selects the list and the row, and opens nothing"
  (start!)
  (desk!)
  (click! (part "C" "agent-list-mark"))
  (check-equal? '(#t "C" "desk" ()) (list (in-list?) (at) (shown) (take-done!))))

(test "RET twice on an agent that asks approves nothing"
  (start!)
  (go! '(needs "A"))
  (press! "RET RET")
  (check-equal? '((open "A")) (take-done!)))

(define (menu-entry label)
  (find (lambda (e) (let ([text (test-user:element-text e)]) (and (>= (string-length text) (string-length label)) (string=? label (substring text (- (string-length text) (string-length label)) (string-length text))))))
        (agent-list-test:elements "transient-entry")))

(test "the menu acts on the row at point, by its keys and by a click; from the header's button too"
  (start!)
  (go! "B")
  (press! "? k")
  (check-equal? '((stop "B")) (take-done!))
  (click! (agent-list-test:button (car (agent-list-test:elements "split-header")) "More"))
  (check-equal? "B" (test-user:element-text (car (agent-list-test:elements "transient-title"))))
  (check (menu-entry (string-append "Show " (path-last (getenv "HOME")))))
  (click! (menu-entry "Stop its turn"))
  (check-equal? '((stop "B")) (take-done!))
  (press! "? v")
  (check (member '("Working") (rows)))
  (press! "v")
  (check (member '("shop") (rows)))
  (press! "C-g"))

(test "the menu acts on the agent it was opened for and names it, though that one goes and another comes to point; on a heading it acts on none"
  (start!)
  (agent-list-test:idle "D" shop)
  (go! "C")
  (press! "?")
  (agent-list-test:gone! "C")
  (check-equal? '("D" "C") (list (at) (test-user:element-text (car (agent-list-test:elements "transient-title")))))
  (check-equal? '("C has ended") (map cadr (test-runner:shown-reports-during (lambda () (press! "K")))))
  (check-equal? '() (take-done!))
  (go! '("shop"))
  (check-equal? '("No agent here") (map cadr (test-runner:shown-reports-during (lambda () (press! "? K")))))
  (check-equal? '() (take-done!)))

(test "the menu's Rename, Preview and Open act on its agent"
  (start!)
  (go! "C")
  (options:set! ask:line-reader (lambda (question . more) "Third"))
  (press! "? r")
  (options:unset! ask:line-reader)
  (check-equal? "Third" (at))
  (press! "? SPC")
  (check-equal? '("C" #t) (list (shown) (previewing?)))
  (press! "? RET")
  (check-equal? '("C" #f) (list (shown) (previewing?))))

(test "a right click and C-. read an action on the row's agent, whose title answers no prompt"
  (start!)
  (test-user:click-element! (part "B" "agent-list-title") "<mouse-3>")
  (press! "k")
  (check-equal? '((stop "B")) (take-done!))
  (set! asked #f)
  (with-answer void (lambda () (press! "C-. K")))
  (check-equal? '("B is working; end it? " ((end "B"))) (list asked (take-done!))))

(define started '())

(define (choices folder) (list (cons "Fake chat" (lambda () (set! started (cons folder started)))) ))

(test "+ starts an agent in the row's folder: an agent's, a project's, else the current project's; with no agent the list offers them"
  (hooks:add! agents:starters choices)
  (start!)
  (go! "B")
  (press! "+")
  (go! '("api"))
  (press! "+")
  (go! 'needs)
  (press! "+")
  (agent-list-test:click-button! '("api") "Start an agent here")
  (check-equal? (list api (agent-list-test:home-root) api shop) started)
  (set! started '())
  (agent-list-test:forget-all!)
  (check-equal? '(empty offer "Fake chat") (rows))
  (go! "Fake chat")
  (press! "RET")
  (click! (part "Fake chat" "agent-list-note"))
  (check-equal? 2 (length started))
  (hooks:remove! agents:starters choices))

(define (count) (map test-user:element-text (agent-list-test:elements "agent-list-attention")))

(test "agent-list:attention counts those that need you, says nothing when none does, and a click shows the list"
  (tables:set! status-line:segments agent-list:attention (status-line:left 60))
  (start!)
  (desk!)
  (check-equal? '("1 agent needs you") (count))
  (agent-list-test:asks "D" shop "two")
  (check-equal? '("2 agents need you") (count))
  (click! (car (agent-list-test:elements "agent-list-attention")))
  (check (eq? (agent-list:buffer) (views:buffer (layout:selected-view))))
  (agent-list-test:forget-all!)
  (check-equal? '() (count))
  (tables:remove! status-line:segments agent-list:attention))

(test "M-x offers the list's commands only in the list, and outside it they say so"
  (define (offered? view) (modes:command-for-view? agent-list:next-scope view))
  (check-equal? '(#t #f) (map offered? (list (agent-list-test:view) (agent-list-test:user))))
  (check-raises (test-runner:raised-with 'agent-list:next-scope "Not in an agent list")
    (views:call-with-view (agent-list-test:user) agent-list:next-scope)))
