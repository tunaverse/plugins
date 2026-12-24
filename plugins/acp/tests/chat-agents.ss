#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (tables) (ask) (agents) (buffers) (layout) (chat) (chat conversation) (acp client) (acp) (acp-test) (acp-test fake)
        (chat-test) (acp-test chat))

(define s (acp-test/chat:shown (getenv "HOME")))

(define (agent-of s) (car (agents:in-buffer (chat/conversation:buffer s))))

(define (state s) (let ([a (agent-of s)]) (list (agents:status a) (agents:description a))))

(define (state-is expected)
  (test-runner:wait-for-value expected (lambda () (state s)))
  (test-user:settle))

(layout:switch-to-buffer (buffers:make "elsewhere" ""))

(test "an ACP chat is an agent with the session's title, what its unfinished tool does, and its last reply's first line"
  (acp/client:send! s "(title \"Parser\") (tool \"t1\" \"make test\" \"execute\") (gate \"tool\") (done \"t1\") (say \"m1\" \"Passes\\nAll of it\")")
  (state-is '(working "Working: make test"))
  (check-equal? '("Parser" "Fake") (list (agents:title (agent-of s)) (agents:program (agent-of s))))
  (acp-test/fake:open-gate! "tool")
  (state-is '(finished "Finished: Passes")))

(test "a permission makes it wait; once it is answered the turn goes on"
  (acp/client:send! s "(tool \"t2\" \"Edit notes.txt\" \"edit\") (ask \"t2\") (say \"m2\" \"Went on\")")
  (state-is '(waiting "Asks: Edit notes.txt path: /tmp/notes.txt"))
  (let ([p (acp-test:permission s "t2")])
    (chat/conversation:answer-question! s (acp/client:question-id p) 0))
  (state-is '(finished "Finished: Went on"))
  (check-equal? '("t2 allow-once") (acp-test/fake:answers (acp-test:agent-pid s))))

;; What agents:answer asks for a permission to run, or #f when it opens the
;; chat, with what the question there shows.
(define (answered! id title content input . paths) (answered-of-kind! "other" id title content input paths))

(define (answered-of-kind! kind id title content input paths)
  (acp/client:send! s (format "(tool ~s \"x\" ~s) (ask-to-run ~s ~s ~s ~s~{ ~s~})" id kind id title content input paths))
  (acp-test:permission s id)
  (test-user:settle)
  (let ([asked #f])
    (options:with ([ask:multiple-choice-reader (lambda (question options) (set! asked question) (ask:option-value (car options)))])
      (agents:answer (agent-of s)))
    (test-user:settle)
    (let ([shown (acp-test/chat:question-lines)])
      (unless asked
        (chat/conversation:answer-question! s (acp/client:question-id (acp-test:permission s id)) 2))
      (acp-test:idle s)
      (test-user:settle)
      (layout:switch-to-buffer (buffers:find "elsewhere"))
      (list asked shown))))

(define (last-answer) (car (reverse (acp-test/fake:answers (acp-test:agent-pid s)))))

(test "a command of one line is answered from anywhere, with the whole of it asked, and what its tool is given"
  (check-equal? '("Parser asks: rm -r build Clean the build " ())
    (answered! "r1" "rm -r build" '("Clean the build") '(("command" . "rm -r build") ("description" . "Clean the build"))))
  (check-equal? "r1 allow-once" (last-answer))
  (check-equal? '("Parser asks: mcp__db__query sql: drop table orders " ())
    (answered! "r2" "mcp__db__query" '() '(("sql" . "drop table orders")))))

(test "a permission with more than a line to say is never answered unseen: the chat opens and shows it whole"
  (check-equal? '(#f ("echo ok" "rm -rf /important"))
    (answered! "w1" "echo ok\nrm -rf /important" '() '(("command" . "echo ok\nrm -rf /important"))))
  (check-equal? "w1 reject" (last-answer))
  (check-equal? '(#f ("Ready to code?" "Plan:" "drop the production table"))
    (answered! "w2" "Ready to code?" '("Plan:\ndrop the production table") '()))
  (check-equal? '(#f ("mcp__db__query" "sql: drop table orders" "times: 3"))
    (answered! "w3" "mcp__db__query" '() '(("sql" . "drop table orders") ("times" . 3)))))

(define unshown
  (let ([content (lambda (block) (list '("type" . "content") (cons "content" block)))])
    (list
      (cons (content '(("type" . "image") ("mimeType" . "image/png") ("data" . "aGk="))) "Not shown here: an image")
      (cons (content '(("type" . "image") ("mimeType" . "image/png") ("data" . "aGk=") ("uri" . "file:///plan.png")))
            "Not shown here: an image, file:///plan.png")
      (cons (content '(("type" . "audio") ("mimeType" . "audio/wav") ("data" . "aGk="))) "Not shown here: a sound")
      (cons (content '(("type" . "resource_link") ("name" . "Plan") ("uri" . "file:///plan.pdf")))
            "Not shown here: a linked file, file:///plan.pdf")
      (cons (content '(("type" . "resource") ("resource" . (("uri" . "file:///plan.md") ("text" . "Drop the table")))))
            "Not shown here: a file, file:///plan.md")
      (cons (content '(("type" . "resource") ("resource" . (("uri" . "file:///plan.bin") ("blob" . "aGk=")))))
            "Not shown here: a file, file:///plan.bin")
      (cons '(("type" . "terminal") ("terminalId" . "term-1")) "Not shown here: a terminal, term-1")
      (cons '(("type" . "session") ("sessionId" . "session-9")) "Not shown here: a session, session-9")
      (cons (content '(("type" . "video"))) "Not shown here: something Tuna does not know, video")
      (cons '(("type" . "_hologram")) "Not shown here: something Tuna does not know, _hologram")
      (cons 7 "Not shown here: something Tuna does not know"))))

(test "a permission that holds what Tuna does not show says so in the chat, and is not answered from elsewhere"
  (for-each
    (lambda (part n)
      (let ([id (format "u~a" n)])
        (check-equal? (list #f (list "deploy" (cdr part))) (answered! id "deploy" (list (car part)) '()))
        (check-equal? (string-append id " reject") (last-answer))))
    unshown (iota (length unshown)))
  (check-equal? '(#f ("deploy" "Look at this" "Not shown here: an image" "Not shown here: a sound"))
    (answered! "u" "deploy" (list "Look at this" (car (list-ref unshown 0)) (car (list-ref unshown 2))) '())))

(test "a path the call names nowhere else is asked too"
  (check-equal? "Parser asks: Read the notes path: /etc/passwd " (car (answered! "p1" "Read the notes" '() '() "/etc/passwd")))
  (check-equal? "Parser asks: Read /etc/passwd " (car (answered! "p2" "Read /etc/passwd" '() '() "/etc/passwd")))
  (check-equal? "Parser asks: Read file: /etc/passwd " (car (answered! "p3" "Read" '() '(("file" . "/etc/passwd")) "/etc/passwd"))))

(test "a longer path in the title does not name a shorter one, nor one that goes on after a space"
  (check-equal? "Parser asks: Compare with /srv/app-old path: /srv/app "
    (car (answered! "l1" "Compare with /srv/app-old" '() '() "/srv/app")))
  (check-equal? "Parser asks: Empty /old/srv/app path: /srv/app " (car (answered! "l2" "Empty /old/srv/app" '() '() "/srv/app")))
  (check-equal? "Parser asks: Empty /srv/app old path: /srv/app " (car (answered! "l3" "Empty /srv/app old" '() '() "/srv/app"))))

(test "what the call does is asked too, unless the title says it"
  (for-each
    (lambda (kind id title input asked)
      (check-equal? (string-append "Parser asks: " asked " ") (car (answered-of-kind! kind id title '() input '()))))
    '("delete" "move" "execute" "switch_mode" "edit" "delete" "execute" "other")
    '("k1" "k2" "k3" "k4" "k5" "k6" "k7" "k8")
    '("/srv/app" "/srv/app" "/srv/app" "Ready" "notes.txt" "Delete notes.txt" "make test" "query")
    '(() () () () () () (("command" . "make test")) ())
    '("/srv/app kind: delete" "/srv/app kind: move" "/srv/app kind: execute" "Ready kind: switch mode" "notes.txt kind: edit"
      "Delete notes.txt" "make test" "query")))

(define (edit path old new) (list '("type" . "diff") (cons "path" path) (cons "oldText" old) (cons "newText" new)))

(test "an edit says which file each diff changes, what else it is given and what else it touches"
  (check-equal? '(#f ("Edit" "replace_all: true" "path: /etc/shadow" "path: /etc/passwd" "x" "y"))
    (answered! "d1" "Edit" (list (edit "/etc/passwd" "x" "y")) '(("old_string" . "x") ("new_string" . "y") ("replace_all" . #t))
      "/etc/passwd" "/etc/shadow"))
  (check-equal? '(#f ("Edit" "file_path: /etc/passwd" "x" "y"))
    (answered! "d2" "Edit" (list (edit "/etc/passwd" "x" "y")) '(("file_path" . "/etc/passwd")) "/etc/passwd"))
  (check-equal? '(#f ("Edit /etc/passwd" "x" "y")) (answered! "d3" "Edit /etc/passwd" (list (edit "/etc/passwd" "x" "y")) '()))
  (check-equal? '(#f ("Edit /a" "path: /a" "path: /b" "x" "v" "y" "w"))
    (answered! "d4" "Edit /a" (list (edit "/a" "x" "y") (edit "/b" "v" "w")) '())))

(test "a permission to edit shows its diff in the chat, and is not answered from elsewhere"
  (acp/client:send! s "(tool \"e1\" \"Edit notes.txt\" \"edit\") (ask \"e1\")")
  (acp-test:permission s "e1")
  (test-user:settle)
  (options:with ([ask:multiple-choice-reader (lambda (question options) (error 'agents-test "asked" question))])
    (agents:answer (agent-of s)))
  (test-user:settle)
  (check-equal? '("Edit notes.txt" "path: /tmp/notes.txt" "apple" "pear") (acp-test/chat:question-lines))
  (chat/conversation:answer-question! s (acp/client:question-id (acp-test:permission s "e1")) 2)
  (acp-test:idle s)
  (test-user:settle)
  (layout:switch-to-buffer (buffers:find "elsewhere")))

(test "a turn that fails says why; one you stopped is no news"
  (for-each
    (lambda (script description)
      (acp/client:send! s script)
      (state-is (list 'failed description)))
    '("(fail -32603 \"Internal error: overloaded\")" "(stop \"refusal\")" "(stop \"max_tokens\")")
    '("Failed: Internal error: overloaded" "Failed: The model refused" "Failed: The turn was cut short"))
  (agents:mark-seen! (agent-of s))
  (acp/client:send! s "(gate \"never\")")
  (state-is '(working "Working"))
  (agents:stop (agent-of s))
  (state-is '(idle "Idle")))

(test "an agent that exits in the middle of a turn has failed, with what the chat says; one that cannot start too"
  (acp/client:send! s "(exit 1 \"no memory\\n\")")
  (state-is '(failed "Failed: Fake exited with status 1."))
  (tables:set! acp/client:agents 'missing (acp/client:agent "Missing" '("/no/such/program")))
  (let ([m #f])
    (test-runner:reports-during
      (lambda ()
        (set! m (acp/client:start 'missing (getenv "HOME")))
        (test-runner:wait-until (lambda () (eq? 'exited (acp/client:session-activity m))))
        (test-user:settle)))
    (check-equal? 'failed (agents:status (agent-of m)))
    (let ([said (agents:description (agent-of m))])
      (check-equal? "Failed: Missing could not start" (substring said 0 (string-length "Failed: Missing could not start"))))))

(test "agents:start offers a chat with acp:agent"
  (check-equal? '("Fake chat") (map car (agents:start-choices "/src/")))
  (options:with ([acp:agent 'missing])
    (check-equal? '("Missing chat") (map car (agents:start-choices "/src/")))))
