#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (hooks) (buffers) (views) (layout) (files) (projects) (modes) (chat) (chat conversation)
        (acp client) (acp) (acp-test) (acp-test fake) (chat-test) (acp-test chat))

(define home (getenv "HOME"))

(define project (string-append home "/src/tuna/"))

(for-each (lambda (f) (mkdir (string-append home "/" f))) '("src" "src/tuna"))

(call-with-output-file (string-append project "a.txt") (lambda (p) (put-string p "one\ntwo\n")))

(call-with-output-file (string-append project ".project") (lambda (p) (void)))

(options:set! projects:extra-root-markers '(".project"))

(define file-buffer (files:visit (string-append project "a.txt")))

(define activities '())

(hooks:add! acp/client:activity-changed (lambda (s old new) (set! activities (cons (list old new) activities))))

(define (current-buffer) (views:buffer (chat-test:view)))

(layout:switch-to-buffer file-buffer)

(test "acp:open in a file buffer of a project with no ACP chat starts a session of acp:agent in the project, its chat shown in the selected view, point in the prompt; the session goes from starting to idle"
  (test-user:press! "C-c a a")
  (let ([s (car (acp/client:sessions))])
    (check-equal? (list project 'fake) (list (acp/client:session-directory s) (acp/client:session-agent s)))
    (check-equal? "*fake: tuna*" (buffers:name (current-buffer)))
    (check (eq? s (chat-test:current)))
    (check-equal? 'acp:mode (modes:major-mode (current-buffer)))
    (check (modes:derived? (modes:major-mode (current-buffer)) chat:mode))
    (check-equal? (chat/conversation:prompt-end s) (views:point (chat-test:view)))
    (acp-test:idle s)
    (check-equal? '((starting idle)) (reverse activities))))

(define s (car (acp/client:sessions)))

(test "acp:open from a buffer of a project with an ACP chat shows that chat, starts no session and adds nothing to the prompt"
  (layout:switch-to-buffer file-buffer)
  (test-user:press! "C-c a a")
  (check (eq? (chat/conversation:buffer s) (current-buffer)))
  (check-equal? 1 (length (acp/client:sessions)))
  (check-equal? "" (chat-test:prompt-text s)))

(test "with C-u, acp:open always starts a new chat"
  (layout:switch-to-buffer file-buffer)
  (test-user:press! "C-u C-c a a")
  (check-equal? 2 (length (acp/client:sessions)))
  (check-equal? "*fake: tuna*<2>" (buffers:name (current-buffer)))
  (acp-test:idle (cadr (acp/client:sessions)))
  (acp/client:close! (cadr (acp/client:sessions))))

(test "text sent while the session starts waits in the queue, and goes to the agent once the session is made"
  (acp-test/chat:define-agent! 'slow "Slow" '("ACP_FAKE_START_GATE" . "start"))
  (options:set! acp:agent 'slow)
  (layout:switch-to-buffer file-buffer)
  (test-user:press! "C-u C-c a a")
  (let ([slow (chat-test:current)])
    (check-equal? 'starting (acp/client:session-activity slow))
    (test-user:type! "(say \"m1\" \"Hello\")")
    (test-user:press! "RET")
    (test-user:settle)
    (check-equal? '("Waits (say \"m1\" \"Hello\")") (acp-test/chat:texts "chat-queued"))
    (check-equal? "" (chat-test:prompt-text slow))
    (acp-test/fake:open-gate! "start")
    (test-runner:wait-until (lambda () (member '(reply "Hello") (acp-test:transcript slow))))
    (acp-test:idle slow)
    (test-user:settle)
    (check-equal? '() (acp-test/chat:texts "chat-queued"))
    (check-equal? '("Hello") (acp-test/chat:texts "chat-reply"))
    (acp/client:close! slow))
  (options:set! acp:agent 'fake))

(test "an agent whose program is not found leaves its chat a notice naming the command and acp/client:agents, and the session exited"
  (tables:set! acp/client:agents 'missing (acp/client:agent "Missing" '("/nonexistent/acp-agent")))
  (options:set! acp:agent 'missing)
  (layout:switch-to-buffer file-buffer)
  (test-runner:reports-during (lambda () (test-user:press! "C-u C-c a a")) 1)
  (let ([missing (chat-test:current)])
    (test-runner:wait-until (lambda () (eq? 'exited (acp/client:session-activity missing))))
    (test-user:settle)
    (let ([text (cadr (car (acp-test/chat:notices)))] [tail "Its command is (\"/nonexistent/acp-agent\"), in acp/client:agents."])
      (check-equal? tail (substring text (- (string-length text) (string-length tail)) (string-length text))))
    (check-equal? '() (acp-test/chat:elements "ui-button"))
    (check-equal? "Missing · exited" (acp-test/chat:status))
    (acp/client:close! missing))
  (options:set! acp:agent 'fake))

(test "an agent that is not logged in gives its chat a notice with its own login text and the status logged out; the session still starts"
  (acp-test/chat:define-agent! 'out "Out" '("ACP_FAKE_LOGIN" . "unauthenticated"))
  (options:set! acp:agent 'out)
  (layout:switch-to-buffer file-buffer)
  (test-user:press! "C-u C-c a a")
  (let ([out (chat-test:current)])
    (acp-test:idle out)
    (test-user:settle)
    (check-equal? '(("warning" "Out is not logged in: Run 'fake /login' in the terminal")) (acp-test/chat:notices))
    (check-equal? "Out · Default · Manual · logged out" (acp-test/chat:status)))
  (options:set! acp:agent 'fake))
