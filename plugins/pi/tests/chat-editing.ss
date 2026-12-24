#!tuna
(import (tuna) (test) (test-user) (test-runner) (json) (pi client) (chat) (chat source) (chat branches) (chat conversation) (chat looking) (chat-test picking) (pi) (test-pi) (pi-test chat) (pi-test edits))

(pi-test/edits:save!)

(define folder
  (string-append (getenv "HOME") "/agent/sessions/--" (list->string (map (lambda (c) (if (char=? c #\/) #\- c)) (cdr (string->list (getenv "HOME"))))) "--"))

(system (string-append "mkdir -p " folder))

(call-with-output-file (string-append folder "/old.jsonl")
  (lambda (p)
    (for-each (lambda (l) (put-string p (json->string l)) (newline p))
      (list `(("type" . "session") ("version" . 3) ("id" . "old") ("cwd" . ,(getenv "HOME"))) (test-pi:entry "u" #f (test-pi:user-message "Old words"))))))

(define chat (pi-test/chat:started (getenv "HOME") "edited-session"))

(define f (pi-test/chat:fake chat))

(define (look) (list (pi-test/chat:prompt-text chat) (pi-test/chat:texts "chat-place")))

(define (until thunk) (test-runner:wait-until (lambda () (test-user:settle) (thunk)) (lambda () (append (look) (pi-test/chat:texts "chat-notice")))))

(define (edit! text)
  (chat/conversation:set-prompt! chat "a draft")
  (until (lambda () (chat/looking:tree chat)))
  (pi-test/chat:at! chat text)
  (test-user:press! "e")
  (until (lambda () (chat/looking:look-of chat)))
  (test-user:type! " more"))

(chat/conversation:show! chat)

(test "a session that Pi leaves by itself while you edit gives the draft back, and the edit to the history"
  (edit! "And then")
  (test-pi:set-state! f '(("sessionId" . "another")))
  (test-pi:say! f (test-pi:event "agent_settled" '("aborted" . #f)))
  (until (lambda () (equal? "another" (pi/client:chat-session-id chat))))
  (until (lambda () (equal? '("a draft" ()) (look))))
  (check-equal? "And then more" (car (pi:prompt-history)))
  (test-pi:set-state! f '())
  (test-pi:say! f (test-pi:event "agent_settled" '("aborted" . #f)))
  (until (lambda () (equal? "edited-session" (pi/client:chat-session-id chat)))))

(test "no other session is resumed while a message is on its way"
  (edit! "And then")
  (test-pi:hold! f "prompt")
  (test-user:press! "RET")
  (let ([r (test-pi:take-held! f "prompt")])
    (check-equal? '("a message is on its way; C-c C-k stops it") (pi-test/chat:press! "C-c C-r"))
    (check-equal? #f (test-pi:last-request f "switch_session"))
    (test-pi:refuse! f r "No"))
  (until (lambda () (equal? "And then more" (pi-test/chat:prompt-text chat)))))

(test "nor one chosen before the message went"
  (test-user:press! "C-c C-r")
  (chat-test/picking:settled)
  (let* ([sent (spawn-task (lambda (restore) (chat/branches:send-from-place! 'chat:send (chat/source:entry-of chat) chat "late" void)))]
         [r (test-pi:take-held! f "prompt")])
    (check-equal? '("a message is on its way; C-c C-k stops it") (pi-test/chat:reports-during (lambda () (chat-test/picking:pick! "Old"))))
    (check-equal? #f (test-pi:last-request f "switch_session"))
    (test-pi:answer! f "prompt" #f)
    (test-pi:refuse! f r "No")
    (test-runner:join sent)))
