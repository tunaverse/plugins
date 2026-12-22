(import (tuna) (test-user) (test-runner) (agents) (chat) (acp) (acp-chat) (acp-test) (acp-test fake) (acp-chat-test))

(define (finished! title)
  (let ([s (acp-test:started (getenv "HOME"))])
    (test-user:settle)
    (acp-test:turn! s (format "(title ~s) (say \"m1\" \"Done\")" title))
    (test-user:settle)
    s))

(define (agent-of s) (car (agents:in-buffer (chat:buffer s))))

(define working (finished! "Working"))

(define asking (finished! "Asking"))

(finished! "Unseen")
(agents:mark-seen! (agent-of (finished! "Seen")))
(acp:send! working "(gate \"never\")")
(acp:send! asking "(tool \"t1\" \"Edit notes.txt\" \"edit\") (ask \"t1\")")
(acp-test:permission asking "t1")
(test-runner:wait-until (lambda () (= 3 (length (acp-test/fake:history (acp:session-id working))))))
(test-user:settle)
