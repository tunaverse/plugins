#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (design-tokens) (agents) (agents-test) (layout) (views) (agent-list) (agent-list-test)
        (views-test settled))

(define shop agent-list-test:shop)
(define api agent-list-test:api)

(agent-list-test:make-projects!)

(define names (map (lambda (i) (format "Agent ~a" i)) (iota 30)))

(define page (test-browser:open (page-options [width 900] [height 500] [color-scheme (color-scheme dark)])))

(views-test/settled:evaluate page views-test/settled:install-js)

(agent-list-test:asks "Asks" api "one")
(for-each (lambda (name) (agent-list-test:idle name shop)) names)
(agent-list-test:list!)

(define (settle!)
  (test-user:settle)
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id (agent-list-test:view))))

(define (query selector) (test-browser:call (lambda () (page-query page selector))))
(define (box e) (test-browser:call (lambda () (element-box e))))
(define (hover! e) (test-browser:call (lambda () (element-hover! e))))

(define (tops)
  (map (lambda (e) (cons (test-browser:call (lambda () (element-text e))) (exact (round (rectangle-y (box e))))))
       (query ".ui-tree-row:not(:has(.agent-list-where)) .agent-list-title")))

(define (top-of name) (cdr (assoc name (tops))))

(define (moved before after)
  (filter values (map (lambda (b) (let ([a (assoc (car b) after)]) (and a (not (= (cdr a) (cdr b))) (list (car b) (- (cdr a) (cdr b)))))) before)))

(define (buttons-shown)
  (length (filter (lambda (e) (test-browser:call (lambda () (not (equal? "none" (element-style e "display")))))) (query ".ui-tree-row .ui-action"))))

(test "buttons that show under the pointer move no row, nor do an agent that starts, works, finishes or is set aside"
  (settle!)
  (hover! (car (query ".view .line")))
  (let ([before (tops)])
    (hover! (list-ref (query ".agent-list-title") 4))
    (check (> (buttons-shown) 0))
    (check-equal? '() (moved before (tops)))
    (for-each
      (lambda (change!)
        (change!)
        (settle!)
        (check-equal? '() (moved before (tops))))
      (list (lambda () (agent-list-test:working "Agent 2" shop [doing "make a very long thing indeed that will never fit in one line of the list at all"]))
            (lambda () (agent-list-test:idle "Agent 2" shop [turn (agents-test:finished "Done\nand more")]))
            (lambda () (agent-list-test:working "Agent 2" shop [subagents (list (cons 1 (agents:facts [title "Scout"] [program "Sub"] [folder shop] [activity (agents:activity working)])))]))
            (lambda () (agent-list-test:idle "Agent 2" shop))))))

(test "a list scrolled past those on top keeps the rows in sight where they are as others come there and go"
  (agent-list-test:go! "Agent 25")
  (settle!)
  (let ([before (top-of "Agent 25")])
    (check (< (cdr (assoc "Agent 0" (tops))) 0))
    (agent-list-test:asks "Agent 1" shop "two")
    (settle!)
    (check-equal? before (top-of "Agent 25"))
    (agent-list-test:asks "Agent 2" shop "three")
    (agent-list-test:asks "Agent 3" shop "four")
    (settle!)
    (check-equal? before (top-of "Agent 25"))
    (agent-list-test:idle "Agent 1" shop)
    (agent-list-test:idle "Asks" api)
    (settle!)
    (check-equal? before (top-of "Agent 25"))))

(test "no row is wider than the list at 28 columns, and a row's age and its arrow stand apart"
  (agent-list-test:working "Agent 25" shop [subagents (list (cons 1 (agents:facts [title "Scout"] [program "Sub"] [folder shop] [activity (agents:activity working)])))])
  (layout:set-part-attribute! (layout:region-of (agent-list-test:view)) 'size '(columns 28))
  (settle!)
  (let ([panel (box (car (query ".layout-view:has(.agent-list-agent)")))])
    (for-each
      (lambda (e) (let ([b (box e)]) (check (<= (+ (rectangle-x b) (rectangle-width b)) (+ (rectangle-x panel) (rectangle-width panel))))))
      (append (query ".agent-list-title") (query ".agent-list-age"))))
  (let ([age (box (car (query ".ui-tree-row[aria-expanded] .agent-list-age")))]
        [arrow (box (car (query ".ui-tree-row[aria-expanded]:has(.agent-list-age) .ui-tree-chevron")))])
    (check (<= (+ (rectangle-x age) (rectangle-width age)) (+ (rectangle-x arrow) 0.5)))))
