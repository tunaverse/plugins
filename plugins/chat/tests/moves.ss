#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (views) (layout) (buffers) (saved) (commands) (agents) (ui) (kill-ring) (ask) (timers)
        (chat) (chat branches) (chat tree) (chat looking) (chat moves) (chat conversation) (chat source) (chat-test fake-trees) (chat-test) (chat-test picking))

(define home (getenv "HOME"))

(define done (agents:outcome finished))

(define cut (agents:outcome cancelled))

(define t #f)

(define (b) (chat/conversation:buffer t))

(define (at! text) (chat-test:at! (b) text))

(define (texts class) (map test-user:element-text (test-user:elements (test-user:screen) class)))

(define (said) (texts "chat-user-message"))

(define (line) (texts "chat-place"))

(define (prompt) (chat-test:prompt-text t))

(define (press! . keys) (apply append (map (lambda (k) (let ([told (chat-test:press! k)]) (test-user:settle) told)) keys)))

(define (type! text) (test-user:type! text) (test-user:settle))

(define (log) (chat-test/fake-trees:log! t))

(define (until thunk) (test-runner:wait-until thunk (lambda () (list (prompt) (line) (texts "chat-notice") (chat-test/fake-trees:talk-log t)))))

(define (asking? question)
  (let ([asking (chat-test:asking)] [n (string-length question)])
    (and asking (>= (string-length asking) n) (string=? question (substring asking 0 n)))))

(define (answer! question key) (until (lambda () (asking? question))) (press! key))

;; A conversation with an edit of its last message under way over a draft.
(define (editing! ended)
  (set! t (chat-test/fake-trees:start home))
  (chat-test/fake-trees:grow! t `("m1" #f message "First") `("r1" "m1" reply "One" ,done) '("m2" "r1" message "Second") `("r2" "m2" reply "Two" ,ended))
  (chat/conversation:show! t)
  (until (lambda () (chat/looking:tree t)))
  (test-user:settle)
  (type! "a draft")
  (at! "Second")
  (press! "e")
  (type! " again"))

(define (still-editing?)
  (check-equal? '(("Editing what you said Back") #f) (list (line) (chat/moves:move-of t)))
  (press! "C-c C-b")
  (check-equal? '("a draft" ()) (list (prompt) (line))))

(define (kept) (if (null? (chat/moves:%kept)) 'none (chat/moves:%kept)))

(test "what is typed at once after RET stays in the prompt, after the draft that comes back, and RET RET sends one message"
  (editing! cut)
  (chat-test/fake-trees:hold! t)
  (test-user:press-together! "RET RET a b c")
  (test-user:settle)
  (check-equal? '("abc" ("Your message is about to go from here…")) (list (prompt) (line)))
  (check-equal? '("a message is on its way; C-c C-k stops it") (press! "RET"))
  (chat-test/fake-trees:tell! t)
  (until (lambda () (equal? "a draft\nabc" (prompt))))
  (check-equal? '((move "m2" #f) (send "Second again")) (log))
  (until (lambda () (null? (line)))))

(test "what is added to the prompt while the question about a summary stands stays there; a quit gives the message back and keeps the edit"
  (editing! done)
  (press! "RET")
  (until (lambda () (asking? "Summarise")))
  (check-equal? "" (prompt))
  (chat/conversation:add-to-prompt! t "a region")
  (press! "C-g")
  (check-equal? "Second again\na region" (prompt))
  (check-equal? '() (log))
  (chat/conversation:set-prompt! t "Second")
  (still-editing?))

(test "a no to stopping the agent, a stop while it tells its tree, and a refusal each give the message back and keep the edit and its draft"
  (editing! cut)
  (chat-test/fake-trees:work! t #t)
  (press! "RET")
  (answer! "Grower is working" "n")
  (check-equal? "Second again" (prompt))
  (chat-test/fake-trees:work! t #f)
  (test-user:settle)
  (chat-test/fake-trees:hold! t)
  (press! "RET" "C-c C-k")
  (until (lambda () (equal? "Second again" (prompt))))
  (chat-test/fake-trees:tell! t)
  (test-user:settle)
  (check-equal? '() (log))
  (chat-test/fake-trees:refuse-next! t "no key")
  (press! "RET")
  (until (lambda () (pair? (texts "chat-notice"))))
  (check-equal? '("Second again" ("Nothing was sent. Grower refused: no key")) (list (prompt) (texts "chat-notice")))
  (chat/conversation:set-prompt! t "Second")
  (still-editing?))

(test "an agent that moved and did not take the message: the message is in the prompt, the draft after it, and the chat is at the place"
  (editing! cut)
  (chat-test/fake-trees:talk-after-move-set! t "no model")
  (press! "RET")
  (until (lambda () (pair? (texts "chat-notice"))))
  (check-equal? '("Second again\na draft" () ("First")) (list (prompt) (line) (said)))
  (check-equal? '("Grower is at this place, but did not take what you sent: no model") (texts "chat-notice")))

(test "an agent that does not stop is waited for until C-c C-k, which gives the message back"
  (editing! cut)
  (chat-test/fake-trees:talk-keeps-working?-set! t #t)
  (chat-test/fake-trees:work! t #t)
  (press! "RET")
  (answer! "Grower is working" "y")
  (until (lambda () (equal? '("Stopping Grower…") (line))))
  (press! "C-c C-k")
  (until (lambda () (equal? "Second again" (prompt))))
  (check-equal? '((cancel)) (log))
  (chat-test/fake-trees:talk-keeps-working?-set! t #f)
  (chat-test/fake-trees:work! t #f)
  (test-user:settle)
  (chat/conversation:set-prompt! t "Second")
  (still-editing?))

(define batches 0)

(advice-add! batch-ended (lambda (ended) (set! batches (+ batches 1)) (ended)))

(define (batches-in seconds)
  (let ([before batches] [over? #f])
    (timers:run-after seconds (lambda () (set! over? #t)))
    (test-runner:wait-until (lambda () over?))
    (- batches before)))

(define (summarising!)
  (editing! done)
  (press! "RET")
  (answer! "Summarise" "s")
  (until (lambda () (chat-test/fake-trees:talk-waiting t)))
  (test-user:settle)
  (check-equal? '("Summarising what you leave…") (line)))

(define (run! command) (chat-test:reports-during (lambda () (chat-test:run! command))))

(test "while a move stands, whatever would change the place, the session or the turn says so and does nothing, and the agent counts as working"
  (summarising!)
  (type! "next")
  (at! "First")
  (check-equal? (map (lambda (i) "a message is on its way; C-c C-k stops it") (iota 10))
    (apply append (map run! (list chat:send chat/branches:edit chat/branches:earlier-version chat/branches:back chat/branches:go-on chat:fork chat:new-session chat:follow-up
                                  chat:send-now chat/branches:later-version))))
  (check-equal? '("a message is on its way; C-c C-k stops it") (press! "C-c C-p" "/"))
  (check-equal? (agents:status-name working) (agents:status (car (agents:in-buffer (b)))))
  (options:with ([ask:y-or-n-reader (lambda (question) (check-equal? "Grower is working; stop it and kill the chat? " question) #f)])
    (buffers:kill! (b)))
  (check (buffers:live? (b)))
  (chat-test/fake-trees:summarised! t #t)
  (until (lambda () (equal? "a draft\nnext" (prompt))))
  (check-equal? '((move "m2" #t) (send "Second again")) (log)))

(test "the tree may be opened, walked and closed during a move, does not lead the chat, and takes neither RET nor f"
  (summarising!)
  (press! "C-c C-t")
  (until (lambda () (chat/tree:showing? t)))
  (press! "p" "p" "p")
  (batches-in 1/5)
  (test-user:settle)
  (check-equal? '(("First") ("Summarising what you leave…")) (list (said) (line)))
  (check-equal? '("a message is on its way; C-c C-k stops it" "a message is on its way; C-c C-k stops it") (append (press! "RET") (press! "f")))
  (press! "q")
  (check-equal? '("Summarising what you leave…") (line))
  (chat-test/fake-trees:summarised! t #t)
  (until (lambda () (equal? "a draft" (prompt))))
  (check-equal? '((move "m2" #t) (send "Second again")) (log)))

(test "a move the tree asked for ends as well when its summary is refused, and holds back what is typed meanwhile"
  (editing! done)
  (press! "C-c C-b" "C-c C-t")
  (until (lambda () (chat/tree:showing? t)))
  (ui:reveal-tree-row! (chat-test:view) "r1")
  (press! "C-u" "RET")
  (answer! "Summarise" "s")
  (until (lambda () (chat-test/fake-trees:talk-waiting t)))
  (press! "q" "M->")
  (check-equal? '("a move is under way; C-c C-k stops it") (press! "RET"))
  (check-equal? "a draft" (prompt))
  (press! "C-c C-k")
  (until (lambda () (not (chat/moves:move-of t))))
  (test-user:settle)
  (check-equal? '("a draft" () () ("First" "Second")) (list (prompt) (texts "chat-notice") (line) (said))))

(test "the reason that an agent gives is said first, and what is new there after it, which the next RET knows"
  (editing! cut)
  (chat-test/fake-trees:refuse-next! t "gone on")
  (chat-test/fake-trees:hold! t)
  (press! "RET")
  (chat-test/fake-trees:tell! t)
  (until (lambda () (pair? (texts "chat-notice"))))
  (check-equal? '("Nothing was sent. Grower refused: gone on") (texts "chat-notice"))
  (check-equal? "Second again" (prompt))
  (chat-test/fake-trees:refuse-next! t "gone on" (lambda () (chat-test/fake-trees:grow! t '("m9" "r2" message "Elsewhere"))))
  (press! "RET")
  (until (lambda () (= 3 (length (texts "chat-notice")))))
  (check-equal? '("Nothing was sent. Grower refused: gone on" "Nothing was sent. Grower refused: gone on"
                  "Grower has gone on where it is since you came here. Do it again to go on from here all the same, or Back shows what is new.")
    (texts "chat-notice"))
  (press! "RET")
  (until (lambda () (null? (line))))
  (check-equal? '((move "m2" #f) (send "Second again")) (log)))

(test "an agent that refuses and then does not answer: the message is back all the same, and nothing holds the chat"
  (editing! cut)
  (chat-test/fake-trees:refuse-next! t "no" (lambda () (chat-test/fake-trees:hold! t)))
  (press! "RET")
  (until (lambda () (pair? (texts "chat-notice"))))
  (check-equal? '("Second again" ("Editing what you said Back") #f) (list (prompt) (line) (chat/moves:move-of t)))
  (chat-test/fake-trees:tell! t))

(test "an agent's command from the menu is refused while you edit"
  (editing! cut)
  (check-equal? '("send the message you edit, or go back first") (press! "C-c C-p" "/"))
  (check-equal? "Second again" (prompt))
  (chat/conversation:set-prompt! t "Second")
  (still-editing?))

(test "with the tree over an edit, RET shows where the edit goes, and the next RET sends it there"
  (editing! cut)
  (press! "C-c C-t")
  (until (lambda () (chat/tree:showing? t)))
  (ui:reveal-tree-row! (chat-test:view) "r1")
  (press! "n" "p")
  (until (lambda () (equal? '("Looking about, the message you edit kept") (line))))
  (press! "C-x o" "M->")
  (check-equal? '("This is where your edit goes; the same key again sends it") (press! "RET"))
  (check-equal? '(("First") ("Editing what you said Back") "Second again" ()) (list (said) (line) (prompt) (log)))
  (press! "RET")
  (until (lambda () (null? (line))))
  (check-equal? '((move "m2" #f) (send "Second again")) (log)))

;; The chat goes and comes back on its session, as with a restart: by then
;; the agent may have done nothing, moved, or taken the message.
(define (come-back! change!)
  (options:with ([ask:y-or-n-reader (lambda (question) #t)]) (buffers:kill! (b)))
  (test-user:settle)
  (change!)
  (set! t (chat-test/fake-trees:again! t))
  (chat/conversation:show! t)
  (test-user:settle))

(define not-sure "This may not have been sent; look before you send it again.")

(define not-sent "What was on its way was not sent: the chat ended before it could be.")

(test "a message that was moving when the chat ended comes back over its edit and draft, and the chat does not claim to know"
  (summarising!)
  (come-back! void)
  (until (lambda () (equal? "Second again" (prompt))))
  (until (lambda () (equal? '("First") (said))))
  (check-equal? (list not-sure) (texts "chat-notice"))
  (check-equal? 'none (kept))
  (chat/conversation:set-prompt! t "Second")
  (still-editing?))

(test "when the agent had moved, the message and then the draft are in the prompt, and the edit is over"
  (summarising!)
  (come-back! (lambda () (chat-test/fake-trees:add! t "s" "r1" 'summary "[branch summary]")))
  (until (lambda () (equal? "Second again\na draft" (prompt))))
  (check-equal? '(() none) (list (line) (kept)))
  (check-equal? (list (string-append not-sure " Grower is at the place it was meant for.")) (texts "chat-notice")))

(test "when the agent had taken it, only the draft comes back"
  (summarising!)
  (come-back! (lambda () (chat-test/fake-trees:add! t "s" "r1" 'summary "[branch summary]") (chat-test/fake-trees:add! t "n" "s" 'message "Second again")))
  (until (lambda () (equal? "a draft" (prompt))))
  (check-equal? '(() () none) (list (line) (texts "chat-notice") (kept))))

(test "words that somebody else said there are not taken for the message"
  (summarising!)
  (come-back! (lambda () (chat-test/fake-trees:add! t "n" "r1" 'message "Other words")))
  (until (lambda () (pair? (texts "chat-notice"))))
  (check-equal? '("Second again" #t none) (list (prompt) (equal? (list not-sure) (texts "chat-notice")) (kept))))

(test "a message that its agent was not asked to take yet is given back at once, though the agent works"
  (editing! cut)
  (chat-test/fake-trees:work! t #t)
  (press! "RET")
  (until (lambda () (asking? "Grower is working")))
  (let ([old t])
    (chat-test/fake-trees:end! t)
    (test-user:settle)
    (press! "C-g")
    (set! t (chat-test/fake-trees:again! old)))
  (chat-test/fake-trees:work! t #t)
  (chat/conversation:show! t)
  (test-user:settle)
  (check-equal? (list "Second again" (list not-sent) 'none) (list (prompt) (texts "chat-notice") (kept)))
  (chat-test/fake-trees:work! t #f))

(test "what became of one that was moving is not judged while the agent works"
  (summarising!)
  (let ([old t])
    (chat-test/fake-trees:end! t)
    (test-user:settle)
    (set! t (chat-test/fake-trees:again! old))
    (chat-test/fake-trees:work! t #t)
    (chat/conversation:show! t)
    (chat/looking:read-tree! (chat/source:entry-of t) t)
    (test-user:settle)
    (check-equal? '("" ("A message from before waits until the agent tells its conversation; C-c C-k gives it back")) (list (prompt) (line)))
    (chat-test/fake-trees:add! t "n" "r1" 'message "Second again")
    (chat-test/fake-trees:work! t #f)
    (until (lambda () (equal? "a draft" (prompt))))
    (check-equal? '(() ()) (list (line) (texts "chat-notice")))))

(test "a chat closed while its agent is told to stop leaves nothing that waits, and its message to the next chat"
  (editing! cut)
  (chat-test/fake-trees:talk-keeps-working?-set! t #t)
  (chat-test/fake-trees:work! t #t)
  (press! "RET")
  (answer! "Grower is working" "y")
  (until (lambda () (equal? '("Stopping Grower…") (line))))
  (let ([old t])
    (chat-test/fake-trees:end! t)
    (test-user:settle)
    (check (< (batches-in 1/5) 100))
    (set! t (chat-test/fake-trees:again! old))
    (chat/conversation:show! t)
    (test-user:settle)
    (check-equal? (list "Second again" (list not-sent)) (list (prompt) (texts "chat-notice")))))

(test "a question answered after its chat was closed sends nothing, since the next chat gives the message back"
  (editing! done)
  (press! "RET")
  (until (lambda () (asking? "Summarise")))
  (let ([old t])
    (chat-test/fake-trees:end! t)
    (test-user:settle)
    (press! "n")
    (check-equal? '() (chat-test/fake-trees:log! old))
    (set! t (chat-test/fake-trees:again! old))
    (chat/conversation:show! t)
    (test-user:settle)
    (check-equal? (list "Second again" (list not-sent)) (list (prompt) (texts "chat-notice")))))

(test "what a closed chat's agent answers late changes nothing of what the next chat finds"
  (summarising!)
  (let ([old t])
    (chat-test/fake-trees:end! t)
    (test-user:settle)
    (chat-test/fake-trees:summarised! old #f)
    (test-user:settle)
    (check-equal? "Second again" (vector-ref (car (chat/moves:%kept)) 4))
    (set! t (chat-test/fake-trees:again! old))
    (chat/conversation:show! t)
    (until (lambda () (equal? "Second again" (prompt))))
    (until (lambda () (equal? '("Editing what you said Back") (line))))
    (check-equal? 'none (kept))))

(test "until the agent tells its conversation the message waits, and C-c C-k gives it back"
  (summarising!)
  (options:with ([ask:y-or-n-reader (lambda (question) #t)]) (buffers:kill! (b)))
  (set! t (chat-test/fake-trees:again! t))
  (chat-test/fake-trees:hold! t)
  (chat/conversation:show! t)
  (test-user:settle)
  (check-equal? '("A message from before waits until the agent tells its conversation; C-c C-k gives it back") (line))
  (type! "new")
  (check-equal? '("a message from before waits until the agent tells its conversation; C-c C-k gives it back") (press! "RET"))
  (press! "C-c C-k")
  (check-equal? (list "Second again\nnew" (list not-sure)) (list (prompt) (texts "chat-notice")))
  (chat-test/fake-trees:tell! t))

(test "a place that cannot be read yet is kept, its text and draft too, and shown once the agent tells its tree"
  (editing! cut)
  (buffers:kill! (b))
  (set! t (chat-test/fake-trees:again! t))
  (chat-test/fake-trees:reachable! t #f)
  (chat/conversation:show! t)
  (test-user:settle)
  (check-equal? '("Second again" ("Editing what you said · shown once Grower tells its conversation Back")) (list (prompt) (line)))
  (press! "RET")
  (until (lambda () (pair? (texts "chat-notice"))))
  (check-equal? '("Second again" ("Nothing was sent. Grower refused: not connected")) (list (prompt) (texts "chat-notice")))
  (chat-test/fake-trees:reachable! t #t)
  (until (lambda () (equal? '("First") (said))))
  (chat/conversation:set-prompt! t "Second")
  (still-editing?))

(test "a place that is no more ends the edit, its text in the prompt and its draft after it"
  (editing! cut)
  (buffers:kill! (b))
  (let ([old t])
    (set! t (chat-test/fake-trees:start home (chat-test/fake-trees:talk-session old)))
    (chat-test/fake-trees:grow! t '("x" #f message "Other"))
    (chat/conversation:show! t)
    (until (lambda () (null? (line))))
    (check-equal? '("Second again\na draft" ("The place this chat showed is not in the conversation any more. What is in the prompt goes to its end."))
      (list (prompt) (texts "chat-notice")))))

(test "an agent's command from the menu goes from the branch shown"
  (editing! cut)
  (press! "C-c C-b" "M->" "C-a" "C-k")
  (at! "Second")
  (chat-test/fake-trees:grow! t '("m3" "r1" message "Third") `("r3" "m3" reply "Three" ,cut))
  (test-user:settle)
  (at! "Third")
  (press! "[")
  (press! "C-c C-p" "/")
  (chat-test/picking:pick! "review")
  (press! "RET")
  (until (lambda () (equal? '((move "r2" #f) (send "/review")) (chat-test/fake-trees:talk-log t)))))

(test "on another branch the last reply and the messages to fork from are that branch's, and a compaction is refused"
  (log)
  (chat-test/fake-trees:at! t "r3")
  (test-user:settle)
  (at! "Third")
  (press! "[")
  (chat-test:run! chat:copy-last-reply)
  (check-equal? "Two" (kill-ring:text (kill-ring:current)))
  (press! "C-c C-p" "f")
  (check-equal? '("Second" "First" "/review") (chat-test/picking:texts))
  (press! "C-g")
  (options:with ([ask:line-reader (lambda (question default) "")])
    (check-equal? '("Grower compacts the branch it is on, which this is not; go on from here first, or back") (run! chat:compact)))
  (press! "C-c C-b"))

(test "a new session while editing gives the draft back and leaves the edited text in the history"
  (editing! cut)
  (options:with ([ask:y-or-n-reader (lambda (question) #t)]) (chat-test:run! chat:new-session))
  (test-user:settle)
  (set! t (chat-test:current))
  (check-equal? '("a draft" "Second again" ()) (list (prompt) (car (chat-test/fake-trees:history)) (line))))

(test "the tree leads the chat no more once another window is selected"
  (editing! cut)
  (press! "C-c C-b")
  (chat-test/fake-trees:grow! t '("m3" "r1" message "Third") `("r3" "m3" reply "Three" ,cut))
  (press! "C-c C-t")
  (until (lambda () (chat/tree:showing? t)))
  (ui:reveal-tree-row! (chat-test:view) "m3")
  (test-user:press-together! "n C-x o")
  (until (lambda () (eq? (b) (views:buffer (chat-test:view)))))
  (test-user:settle)
  (test-runner:wait-for-batch)
  (check-equal? '("First" "Third‹ 2 of 2 ›") (said)))
