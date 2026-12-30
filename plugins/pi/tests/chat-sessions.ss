#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (keys) (buffers) (views) (layout) (files) (json) (projects) (chat) (chat conversation) (chat-test)
        (chat-test picking) (pi client) (pi) (test-pi) (pi-test chat) (only (host) host-set-modified-time!))

(define (local-time year month day hour)
  (time-second (date->time-utc (make-date 0 0 0 hour day month year (date-zone-offset (current-date))))))

(define (write-session! folder id lines modified)
  (let ([path (string-append folder "/" id ".jsonl")])
    (call-with-output-file path
      (lambda (p) (for-each (lambda (l) (put-string p (json->string l)) (newline p)) lines))
      'replace)
    (host-set-modified-time! path modified)
    path))

(keys:bind! keys:global "C-c p r" chat:resume)

(define home (getenv "HOME"))

(define project (string-append home "/src/tuna"))

(system (string-append "mkdir -p " project "/lib"))

(call-with-output-file (string-append project "/.project") (lambda (p) (void)))

(options:set! projects:extra-root-markers '(".project"))

(call-with-output-file (string-append project "/lib/a.txt") (lambda (p) (put-string p "one\n")))

(define file-buffer (files:visit (string-append project "/lib/a.txt")))

(define folder
  (string-append home "/agent/sessions/--" (list->string (map (lambda (c) (if (char=? c #\/) #\- c)) (cdr (string->list project)))) "--"))

(system (string-append "mkdir -p " folder))

(define (session-header id) `(("type" . "session") ("version" . 3) ("id" . ,id) ("cwd" . ,project)))

(define aaa
  (write-session! folder "aaa"
    (list (session-header "aaa") (test-pi:entry "u" #f (test-pi:user-message "Fix the\nbuild"))
          (test-pi:entry "a" "u" (test-pi:assistant-message "stop" (test-pi:text-block "Done")))
          '(("type" . "session_info") ("id" . "i") ("parentId" . "a") ("name" . "Build fix")))
    (local-time 2020 1 1 10)))

(define bbb
  (write-session! folder "bbb" (list (session-header "bbb") (test-pi:entry "u" #f (test-pi:user-message "Review the parser")))
    (local-time 2020 1 2 10)))

(define chat (pi-test/chat:started (string-append project "/")))

(define f (pi-test/chat:fake chat))

(define (switched-to) (let ([r (test-pi:last-request f "switch_session")]) (and r (cdr (assoc "sessionPath" r)))))

(chat/conversation:show! chat)

(test "C-c C-r reads one of the chat folder's sessions, newest first, by name else first message, with age and length, and goes on in it"
  (test-user:press! "C-c C-r")
  (check-equal? '("Review the parser" "Build fix") (chat-test/picking:texts))
  (check-equal? '("1 message" "2 messages") (map (lambda (row) (cdr (caddr row))) (chat-test/picking:rows)))
  (check-equal? '("2020 Jan 02" "2020 Jan 01") (map (lambda (row) (cdr (cadr row))) (chat-test/picking:rows)))
  (chat-test/picking:pick! "build")
  (test-runner:wait-until (lambda () (equal? aaa (switched-to)))))

(define (working!) (test-pi:set-state! f '(("isStreaming" . #t))) (test-pi:say! f (test-pi:event "agent_start")) (test-runner:wait-until (lambda () (pi/client:chat-working? chat))))

(define (settled!) (test-pi:set-state! f '()) (test-pi:say! f (test-pi:event "agent_settled" '("aborted" . #f))) (test-runner:wait-until (lambda () (not (pi/client:chat-working? chat)))))

(test "while Pi works, resuming asks first"
  (working!)
  (let ([before (length (test-pi:requests f))])
    (test-user:press! "C-c C-r")
    (chat-test/picking:settled)
    (test-user:press! "RET")
    (check-equal? "Pi is working; stop it and resume another session? (y or n) " (chat-test:asking))
    (test-user:press! "n")
    (check-equal? #f (member "switch_session" (list-tail (test-pi:request-types f) before)))
    (test-user:press! "C-c C-r")
    (chat-test/picking:settled)
    (test-user:press! "RET y")
    (test-runner:wait-until (lambda () (member "switch_session" (list-tail (test-pi:request-types f) before)))))
  (settled!))

(test "outside a chat, resuming starts a chat on the session in the buffer's project; a session a live chat is on shows that chat"
  (layout:switch-to-buffer file-buffer)
  (test-user:press! "C-c p r")
  (check-equal? '("Review the parser" "Build fix") (chat-test/picking:texts))
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (chat/conversation:conversation-of (views:buffer (chat-test:view)))))
  (check-equal? 2 (length (pi/client:chats)))
  (let ([resumed (chat/conversation:conversation-of (views:buffer (chat-test:view)))])
    (check-equal? (list "bbb" (string-append project "/")) (list (pi/client:chat-session-id resumed) (pi/client:chat-directory resumed)))
    (layout:switch-to-buffer file-buffer)
    (test-user:press! "C-c p r")
    (chat-test/picking:settled)
    (test-user:press! "RET")
    (check-equal? 2 (length (pi/client:chats)))
    (check (eq? resumed (chat/conversation:conversation-of (views:buffer (chat-test:view)))))
    (pi/client:stop! resumed)))

(test "/resume takes what follows it: a session's name or first message resumes it at once, other text starts the read with it"
  (chat/conversation:show! chat)
  (test-user:type! "/resume Review the parser")
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (equal? bbb (switched-to))))
  (check-equal? #f (chat-test/picking:session))
  (test-user:type! "/resume Rev")
  (test-user:press! "RET")
  (chat-test/picking:settled)
  (check-equal? '("Rev" ("Review the parser")) (list (chat-test/picking:input) (chat-test/picking:texts)))
  (test-user:press! "C-g"))

(test "a folder with no session of Pi's raises"
  (let ([empty (string-append home "/empty")])
    (mkdir empty)
    (call-with-output-file (string-append empty "/n.txt") (lambda (p) (put-string p "n\n")))
    (layout:switch-to-buffer (files:visit (string-append empty "/n.txt")))
    (check-equal? (list (string-append "no saved session in " empty "/"))
      (map condition-message (test-runner:reports-during (lambda () (test-user:press! "C-c p r")) 1)))))

(test "resuming a read-only session from a chat with full access opens a read-only chat beside it, even while it works"
  (pi/client:stop! (pi-test/chat:started (string-append project "/") "bbb" (pi/client:access read-only)))
  (chat/conversation:show! chat)
  (working!)
  (let ([full-session (pi/client:chat-session-id chat)] [before (length (test-pi:requests f))])
    (define (shown) (chat/conversation:conversation-of (views:buffer (chat-test:view))))
    (define (switched?) (and (member "switch_session" (list-tail (test-pi:request-types f) before)) #t))
    (test-user:type! "/resume Review the parser")
    (test-user:press! "RET")
    (test-runner:wait-until (lambda () (or (switched?) (chat-test:asking) (not (eq? (shown) chat)))))
    (check-equal? '(#f #f) (list (switched?) (chat-test:asking)))
    (let ([resumed (shown)])
      (check-equal? (list "bbb" (pi/client:access read-only))
        (list (pi/client:chat-session-id resumed) (pi/client:chat-access resumed)))
      (check (member "--no-mcp" (test-pi:arguments (pi-test/chat:fake resumed))))
      (check (memq chat (pi/client:chats)))
      (check-equal? (list full-session (pi/client:access full))
        (list (pi/client:chat-session-id chat) (pi/client:chat-access chat)))
      (pi/client:stop! resumed)))
  (settled!))
