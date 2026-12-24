#!tuna
(import (tuna) (test) (test-user) (test-runner) (keys) (options) (buffers) (views) (layout) (files) (chat) (chat conversation) (acp client) (acp)
        (acp-test) (acp-test fake) (chat-test) (chat-test picking) (acp-test chat) (only (host) host-set-modified-time!))

(keys:bind! keys:global "C-c a R" chat:resume)

(define home (getenv "HOME"))

(define folder (string-append home "/"))

(call-with-output-file (string-append home "/notes.txt") (lambda (p) (put-string p "one\n")))

(define file-buffer (files:visit (string-append home "/notes.txt")))

(define (ends-with? s end)
  (and (>= (string-length s) (string-length end)) (string=? end (substring s (- (string-length s) (string-length end)) (string-length s)))))

(define (meta-file id) (string-append (acp-test/fake:folder) "/sessions/" id ".meta"))

(define (aged! s seconds-ago)
  (host-set-modified-time! (meta-file (acp/client:session-id s)) (- (time-second (current-time)) seconds-ago)))

(define (kept! title seconds-ago . options)
  (let ([s (acp-test:started folder)])
    (acp-test:turn! s (string-append "(title \"" title "\") (say \"kept\" \"Kept " title "\")"))
    (for-each (lambda (pair)
                (acp/client:set-config-option! s (find (lambda (o) (equal? (acp/client:config-option-id o) (car pair))) (acp/client:session-config-options s))
                  (cdr pair)))
              options)
    (let ([id (acp/client:session-id s)])
      (acp/client:close! s)
      (aged! s seconds-ago)
      id)))

(define parser (kept! "Parser" (* 3 60 60) '("model" . "haiku")))

(define build (kept! "Build" (* 2 24 60 60)))

(define s (acp-test/chat:shown folder))

(define (loads s) (acp-test/chat:requests s "session/load"))

(define (param request key) (cdr (assoc key (cdr (assoc "params" request)))))

(test "C-c C-r reads the folder's saved sessions, newest first, each by title, else id, with its age as every picker writes one, and the chat goes on in the one read, loaded with the options set in it"
  (test-user:press! "C-c C-r")
  (let ([rows (chat-test/picking:rows)])
    (check-equal? (list (acp/client:session-id s) (list "Parser" (cons 'shadow "3h ago")) (list "Build" (cons 'shadow "2d ago")))
                  (cons (car (car rows)) (cdr rows)))
    (check (ends-with? (cdr (cadr (car rows))) "s ago")))
  (test-user:type! "Pars")
  (chat-test/picking:settled)
  (let ([b (chat/conversation:buffer s)])
    (test-user:press! "RET")
    (test-runner:wait-until (lambda () (not (eq? s (chat-test:current)))))
    (let ([resumed (chat-test:current)])
      (acp-test:idle resumed)
      (check-equal? parser (acp/client:session-id resumed))
      (check (eq? b (chat/conversation:buffer resumed)))
      (check (eq? b (views:buffer (chat-test:view))))
      (check-equal? #f (memq s (acp/client:sessions)))
      (check-equal? '((user "(title \"Parser\") (say \"kept\" \"Kept Parser\")") (reply "Kept Parser")) (acp-test:transcript resumed))
      (check-equal? '#((("configId" . "model") ("value" . "haiku"))) (param (car (last-pair (loads resumed))) "configOptions"))
      (check-equal? "haiku" (acp/client:config-option-value (acp/client:session-model resumed)))
      (set! s resumed))))

(test "a list of named sessions alone opens though none has a name, so the key that shows the others can be pressed"
  (define (offered) (chat-test/picking:settled) (chat-test/picking:texts))
  (test-user:press! "C-c C-r")
  (let ([all (offered)])
    (check (pair? all))
    (test-user:press! "C-c C-n")
    (check-equal? '() (offered))
    (test-user:press! "C-g")
    (check-equal? '() (chat-test:press! "C-c C-r"))
    (check-equal? '() (offered))
    (test-user:press! "C-c C-n")
    (check-equal? all (offered)))
  (test-user:press! "C-g"))

(define (resume-refused!)
  (test-user:press! "C-c C-r")
  (chat-test/picking:settled)
  (test-user:type! "Build")
  (chat-test/picking:settled)
  (test-user:press! "RET")
  (check-equal? "Fake is working; stop it and resume another session? (y or n) " (acp-test/chat:minibuffer-text))
  (test-user:press! "n")
  (check (eq? s (chat-test:current)))
  (check (memq s (acp/client:sessions))))

(test "while the agent works, resuming asks first, and n leaves the chat on its session"
  (acp/client:send! s "(gate \"resumed\")")
  (test-runner:wait-until (lambda () (acp/client:session-working? s)))
  (resume-refused!)
  (acp-test/fake:open-gate! "resumed")
  (acp-test:idle s))

(test "it asks too while only a subagent works"
  (let ([told! (lambda (state)
                 (acp-test:turn! s
                   (format "(tell #f ((\"sessionUpdate\" . \"subagent_update\") (\"sessionId\" . \"a\") (\"state\" . ((\"state\" . ~s)))))" state)))])
    (told! "running")
    (check-equal? '(#f working) (list (acp/client:session-working? s) (acp/client:session-activity (car (acp/client:session-subagents s)))))
    (resume-refused!)
    (told! "idle")
    (check-equal? 'idle (acp/client:session-activity (car (acp/client:session-subagents s))))))

(test "resuming a session a live chat is on shows that chat, loading nothing"
  (let ([other (acp-test:started folder)])
    (chat/conversation:show! other)
    (chat/conversation:show! s)
    (let ([loads-before (length (loads s))])
      (test-user:press! "C-c C-r")
      (chat-test/picking:settled)
      (test-user:type! (acp/client:session-id other))
      (chat-test/picking:settled)
      (test-user:press! "RET")
      (test-runner:wait-until (lambda () (eq? other (chat-test:current))))
      (check-equal? loads-before (length (loads s)))
      (check (memq s (acp/client:sessions)))
      (layout:switch-to-buffer file-buffer)
      (test-user:press! "C-c a R")
      (chat-test/picking:settled)
      (test-user:type! (acp/client:session-id other))
      (chat-test/picking:settled)
      (test-user:press! "RET")
      (test-runner:wait-until (lambda () (eq? other (chat-test:current))))
      (check-equal? loads-before (length (loads s))))
    (acp/client:close! other)))

(test "outside a chat, chat:resume reads the buffer's folder's sessions and shows a new chat on the one read"
  (layout:switch-to-buffer file-buffer)
  (let ([before (length (acp/client:sessions))])
    (test-user:press! "C-c a R")
    (chat-test/picking:settled)
    (test-user:type! "Build")
    (chat-test/picking:settled)
    (test-user:press! "RET")
    (test-runner:wait-until (lambda () (= (+ before 1) (length (acp/client:sessions)))))
    (let ([resumed (chat-test:current)])
      (check-equal? build (acp/client:session-id resumed))
      (acp-test:idle resumed)
      (check-equal? '((user "(title \"Build\") (say \"kept\" \"Kept Build\")") (reply "Kept Build")) (acp-test:transcript resumed))
      (acp/client:close! resumed))))

(test "a folder with no saved session raises"
  (let ([empty (string-append home "/empty")])
    (mkdir empty)
    (call-with-output-file (string-append empty "/n.txt") (lambda (p) (put-string p "n\n")))
    (layout:switch-to-buffer (files:visit (string-append empty "/n.txt")))
    (check-equal? (list (string-append "no saved session in " empty "/"))
      (map chat-test:message-of (test-runner:reports-during (lambda () (test-user:press! "C-c a R")) 1)))))

(test "with no session of the agent open, the agent started for the list stops once C-g quits the read, holding no session"
  (acp-test/chat:define-agent! 'lister "Lister")
  (options:set! acp:agent 'lister)
  (layout:switch-to-buffer file-buffer)
  (let ([before (acp-test/fake:started)])
    (test-user:press! "C-c a R")
    (chat-test/picking:settled)
    (let ([started (remp (lambda (pid) (memv pid before)) (acp-test/fake:started))])
      (check-equal? 1 (length started))
      (test-user:press! "C-g")
      (check (acp-test/fake:ended-within? started 3))
      (check-equal? '() (filter (lambda (session) (eq? 'lister (acp/client:session-agent session))) (acp/client:sessions)))))
  (options:set! acp:agent 'fake))
