#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (views) (layout) (buffers) (document) (kill-ring) (agents) (ui)
        (chat) (chat branches) (chat tree) (chat rows) (chat conversation) (chat looking) (chat source) (chat-test fake-trees) (chat-test))

(define home (getenv "HOME"))

(define done (agents:outcome finished))

(define t (chat-test/fake-trees:start home))

(chat-test/fake-trees:grow! t
  '("m1" #f message "Fix the login")
  '("r1" "m1" reply "I found two places")
  '("t1" "r1" tool "[read: login.ts]")
  '("t2" "t1" tool "[read: token.ts]")
  `("r2" "t2" reply "Both read" ,done)
  '("a1" "r2" message "Make it last a day")
  '("a2" "a1" reply "It lasts")
  '("a3" "a2" message "Longer")
  '("a4" "a3" reply "A week then")
  '("b1" "r2" message "Log in again")
  '("b2" "b1" reply "Asks again")
  '("m2" "r2" message "Use a token")
  `("r3" "m2" reply "It renews" ,done)
  '("s1" "r3" other "[model: big]"))

(chat/conversation:show! t)

(test-user:settle)

(define b (chat/conversation:buffer t))

(define chat-view (chat-test:view))

(define views-before (length (layout:views)))

(define (texts class) (map test-user:element-text (test-user:elements (test-user:screen) class)))

;; A row's text without its chevron and the letters its buttons' icons
;; have where no icons are loaded.
(define (rows)
  (map (lambda (text)
         (list->string (filter (lambda (c) (not (memv c '(#\▾ #\▸ #\→ #\#)))) (string->list text))))
       (texts "ui-tree-row")))

(define (tree) (views:buffer (chat-test:view)))

(define (here) (let ([row (ui:tree-row-at (chat-test:view))]) (and row (ui:tree-row-key row))))

(define (press! . keys)
  (apply append (map (lambda (k) (let ([told (chat-test:press! k)]) (test-user:settle) told)) keys)))

(define (type! text) (test-user:type! text) (test-user:settle))

(define (go! key) (ui:reveal-tree-row! (chat-test:view) key) (test-user:settle))

(define (open?) (chat/tree:showing? t))

(define (shown-place) (document:text (buffers:document b) 0 (views:point chat-view)))

(define (said) (texts "chat-user-message"))

;; The chat follows once point rests.
(define (says! . messages) (test-runner:wait-until (lambda () (equal? messages (said))) said))

(define (answer! question key)
  (test-runner:wait-until
    (lambda ()
      (let ([asking (chat-test:asking)] [n (string-length question)])
        (and asking (>= (string-length asking) n) (string=? question (substring asking 0 n)))))
    chat-test:asking)
  (press! key))

(define (show!) (press! "C-c C-t") (test-runner:wait-until open?) (test-user:settle))

(define everything
  '("youFix the login" "growerI found two places" "[read: login.ts]" "[read: token.ts]" "growerBoth read"
    "youUse a token3 ways" "youMake it last a day3 more" "youLog in again1 more" "growerIt renews" "you are here"))

(test "C-c C-t shows the tree beside the chat, the current branch flat, other versions closed under theirs, point where you are"
  (show!)
  (check-equal? everything (rows))
  (check-equal? 'here (here))
  (check-equal? (+ views-before 1) (length (layout:views)))
  (check-equal? '(#t #t) (list (and (memq chat-view (layout:views)) #t) (eq? b (views:buffer chat-view))))
  (check-equal? '("Fix the login" "default") (list (buffers:with-buffer (tree) (layout:view-title)) (chat/tree:show-view (chat-test:view)))))

(test "the chat follows point: it shows the row's branch at that message, and the agent is told nothing"
  (go! "m2")
  (press! "n")
  (check-equal? "a1" (here))
  (says! "Fix the login" "Make it last a day‹ 1 of 3 ›" "Longer")
  (check-equal? "Fix the login\nI found two places\nBoth read\n" (shown-place))
  (press! "p" "p" "p")
  (check-equal? "t2" (here))
  (says! "Fix the login" "Use a token‹ 3 of 3 ›")
  (test-runner:wait-until (lambda () (equal? "Fix the login\n" (shown-place))) shown-place)
  (check-equal? '() (texts "chat-place"))
  (check-equal? '() (chat-test/fake-trees:log! t)))

(test "F makes the chat stay, and again makes it show the row's place"
  (go! "a1")
  (press! "F" "n")
  (check-equal? "b1" (here))
  (check-equal? '("Fix the login" "Use a token‹ 3 of 3 ›") (said))
  (press! "F")
  (says! "Fix the login" "Log in again‹ 2 of 3 ›"))

(test "q closes the tree and puts the chat back as it was"
  (press! "q")
  (check-equal? '(#f ("Fix the login" "Use a token‹ 3 of 3 ›") ()) (list (open?) (said) (texts "chat-place")))
  (check-equal? (chat/conversation:prompt-end t) (views:point (chat-test:view)))
  (check (eq? chat-view (chat-test:view))))

(test "with back-on-quit? off the chat stays where the tree led it"
  (options:set! chat/tree:back-on-quit? #f)
  (show!)
  (go! "a1")
  (press! "C-n" "C-p")
  (says! "Fix the login" "Make it last a day‹ 1 of 3 ›" "Longer")
  (press! "q")
  (check-equal? '(#f ("Another branch Go on from here Back")) (list (open?) (texts "chat-place")))
  (options:set! chat/tree:back-on-quit? #t)
  (press! "C-c C-b"))

(test "the views are on Pi's letters, each again goes to the default, and point keeps its row or the nearest above"
  (show!)
  (go! "t2")
  (press! "t")
  (check-equal? '("youFix the login" "growerI found two places" "growerBoth read" "youUse a token3 ways" "youMake it last a day3 more" "youLog in again1 more" "growerIt renews" "you are here") (rows))
  (check-equal? "r1" (here))
  (press! "u")
  (check-equal? '("youFix the login" "youUse a token3 ways" "youMake it last a day1 more" "youLog in again" "you are here") (rows))
  (press! "a")
  (check-equal? "[model: big]" (list-ref (rows) 9))
  (press! "a")
  (check-equal? everything (rows))
  (check-equal? '("No labels: L gives one, and d shows the default view") (press! "l"))
  (check-equal? '("you are here") (rows))
  (press! "o")
  (check-equal? 11 (length (rows)))
  (press! "o" "O" "O")
  (check-equal? '("you are here") (rows))
  (press! "d"))

(test "L labels the row, and its time shows once T says so"
  (go! "r2")
  (press! "L")
  (type! "read all")
  (press! "RET")
  (test-runner:wait-until (lambda () (member "growerBoth readread all" (rows))))
  (check-equal? '("Times of labels") (press! "T"))
  (check-equal? 1 (length (filter (lambda (r) (string=? r "growerBoth readread all0s ago")) (rows))))
  (check-equal? '("Times of every row") (press! "T"))
  (check-equal? '("No times") (press! "T"))
  (press! "l")
  (check-equal? '("growerBoth readread all" "you are here") (rows))
  (press! "l"))

(test "/ narrows as you type by every word in any order; the ways to a match are open; RET keeps it, C-g ends it"
  (press! "/")
  (type! "WEEK a")
  (check-equal? '("youUse a token2 ways" "youMake it last a day" "growerA week then" "you are here") (rows))
  (check-equal? "default · week a" (chat/tree:show-view (find (lambda (v) (eq? 'here (guard (c [#t #f]) (let ([rows (ui:tree-rows (views:buffer v))]) (ui:tree-row-key (car (reverse rows))))))) (layout:views))))
  (press! "RET")
  (check-equal? 4 (length (rows)))
  (press! "C-g")
  (check-equal? everything (map (lambda (r) (if (string=? r "growerBoth readread all") "growerBoth read" r)) (rows)))
  (press! "/")
  (type! "you again")
  (check-equal? '("youUse a token2 ways" "youLog in again" "you are here") (rows))
  (press! "C-g")
  (check-equal? (length everything) (length (rows))))

(test "C-<left> goes to the first row of a stretch, then folds it, and C-<right> unfolds it and goes to the next"
  (go! "r2")
  (press! "C-<left>")
  (check-equal? "m1" (here))
  (press! "M-<left>")
  (check-equal? '("youFix the login+4" "youUse a token3 ways") (list-head (rows) 2))
  (press! "C-<right>")
  (check-equal? (length everything) (length (rows)))
  (press! "M-<right>")
  (check-equal? "m2" (here))
  (press! "C-p" "C-<left>" "C-<left>" "t" "t")
  (check-equal? (length everything) (length (rows))))

(test "w copies what the row says, whole"
  (go! "a1")
  (press! "w")
  (check-equal? "Make it last a day" (kill-ring:text (kill-ring:current))))

(test "what is said while the tree is open comes to it, and point stays where you are"
  (go! 'here)
  (chat-test/fake-trees:grow! t `("m3" "s1" message "And now?") `("r4" "m3" reply "Now this" ,done))
  (test-runner:wait-until (lambda () (member "growerNow this" (rows))))
  (check-equal? 'here (here)))

(test "RET on a message of yours edits it: the tree closes and the prompt is selected"
  (go! "a1")
  (press! "RET")
  (test-runner:wait-until (lambda () (not (open?))))
  (test-user:settle)
  (check-equal? '("Make it last a day" ("Editing what you said Back")) (list (chat-test:prompt-text t) (texts "chat-place")))
  (check (eq? b (views:buffer (chat-test:view))))
  (check-equal? (chat/conversation:prompt-end t) (views:point (chat-test:view))))

(test "looking about in the tree loses no edit, and q goes back to it"
  (type! " or two")
  (show!)
  (go! "b1")
  (press! "C-n" "C-p")
  (says! "Fix the login" "Log in again‹ 2 of 3 ›")
  (check-equal? '("Looking about, the message you edit kept") (texts "chat-place"))
  (press! "q")
  (check-equal? '("Make it last a day or two" ("Editing what you said Back") ("Fix the login"))
    (list (chat-test:prompt-text t) (texts "chat-place") (said)))
  (press! "C-c C-b"))

(test "RET on a reply takes the agent there, after the question about finished work; on a tool's result, after the last of its reply"
  (chat-test/fake-trees:log! t)
  (show!)
  (go! "t1")
  (press! "RET")
  (answer! "Summarise" "n")
  (test-runner:wait-until (lambda () (equal? '((move "t2" #f)) (chat-test/fake-trees:talk-log t))))
  (test-runner:wait-until (lambda () (not (open?))))
  (test-user:settle)
  (check-equal? '(("Fix the login") ()) (list (said) (texts "chat-place"))))

(test "a quit in the question leaves the tree and the agent where they were; C-u RET keeps the tree"
  (chat-test/fake-trees:at! t "r4")
  (test-user:settle)
  (chat-test/fake-trees:log! t)
  (show!)
  (go! "r2")
  (press! "RET")
  (answer! "Summarise" "C-g")
  (check-equal? '(#t ()) (list (open?) (chat-test/fake-trees:log! t)))
  (press! "C-u" "RET")
  (answer! "Summarise" "n")
  (test-runner:wait-until (lambda () (equal? '((move "r2" #f)) (chat-test/fake-trees:talk-log t))))
  (check (open?)))

(test "RET where you are says so"
  (test-user:settle)
  (go! 'here)
  (check (member "You are here" (press! "RET")))
  (check (not (open?))))

(test "f forks at the row"
  (chat-test/fake-trees:log! t)
  (show!)
  (go! "r1")
  (press! "f")
  (check-equal? '(((fork "r1")) "forked" #f) (list (chat-test/fake-trees:log! t) (chat-test:prompt-text t) (open?)))
  (chat/conversation:set-prompt! t "")
  (test-user:settle))

(test "letters search while type-to-search? is on, and C-c with the letter is the command"
  (options:set! chat/tree:type-to-search? #t)
  (show!)
  (press! "u")
  (check-equal? "Search the tree: u" (chat-test:asking))
  (press! "C-g" "C-c u")
  (check-equal? 0 (length (filter (lambda (r) (and (> (string-length r) 6) (string=? "grower" (substring r 0 6)))) (rows))))
  (options:set! chat/tree:type-to-search? #f))

(test "the next tree opens in the view the one before was left in, unless start-view names one"
  (press! "q")
  (show!)
  (check-equal? 0 (length (filter (lambda (r) (and (> (string-length r) 6) (string=? "grower" (substring r 0 6)))) (rows))))
  (press! "q")
  (options:set! chat/tree:start-view 'default)
  (show!)
  (check (pair? (filter (lambda (r) (and (> (string-length r) 6) (string=? "grower" (substring r 0 6)))) (rows))))
  (press! "q"))

(test "ESC twice in an empty prompt shows the tree, forks, or does nothing, as chat:double-escape says; with text it quits alone"
  (press! "M->" "ESC")
  (check (not (open?)))
  (press! "ESC")
  (test-runner:wait-until open?)
  (press! "q" "M->")
  (type! "text")
  (press! "ESC" "ESC")
  (check (not (open?)))
  (press! "C-a" "C-k")
  (options:set! chat:double-escape (chat:escape-choice fork))
  (press! "ESC" "ESC")
  (check-equal? "Fork from message: " (chat-test:asking))
  (press! "C-g")
  (options:set! chat:double-escape (chat:escape-choice none))
  (press! "ESC" "ESC")
  (check (not (open?))))

(test "/tree shows it too, and killing the chat takes its tree along"
  (type! "/tree")
  (press! "RET")
  (test-runner:wait-until open?)
  (let ([tree (tree)])
    (buffers:kill! b)
    (test-runner:wait-until (lambda () (not (buffers:live? tree))))))
