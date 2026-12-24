#!tuna
(import (tuna) (test-user) (test-runner) (agents) (chat) (chat conversation) (acp client) (acp) (acp-test) (acp-test fake) (acp-test chat))

(define (finished! title)
  (let ([s (acp-test:started (getenv "HOME"))])
    (test-user:settle)
    (acp-test:turn! s (format "(title ~s) (say \"m1\" \"Done\")" title))
    (test-user:settle)
    s))

(define (agent-of s) (car (agents:in-buffer (chat/conversation:buffer s))))

(define working (finished! "Working"))

(define asking (finished! "Asking"))

(define (delegates! title state)
  (let ([s (finished! title)])
    (acp-test:turn! s
      (format "~s (say \"m2\" \"Handed on\")"
        (list 'tell #f (list '("sessionUpdate" . "subagent_update") (cons "sessionId" title) '("title" . "Review") (cons "state" state)))))
    (test-user:settle)
    s))

(agents:mark-seen! (agent-of (delegates! "Delegated" '(("state" . "running")))))
(delegates! "Reviewed" '(("state" . "idle") ("stopReason" . "end_turn")))
(finished! "Unseen")
(agents:mark-seen! (agent-of (finished! "Seen")))
(acp/client:send! working "(gate \"never\")")
(acp/client:send! asking "(tool \"t1\" \"Edit notes.txt\" \"edit\") (ask \"t1\")")
(acp-test:permission asking "t1")
(test-runner:wait-until (lambda () (= 3 (length (acp-test/fake:history (acp/client:session-id working))))))
(test-user:settle)
