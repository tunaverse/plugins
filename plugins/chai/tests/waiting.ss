#!tuna
(import (tuna) (test) (test-user) (test-runner) (chai-test) (chai client) (chai records) (chai) (chat) (chat conversation) (chat-test)
        (chat-test pictures) (agents) (buffers) (views))

(chai-test:serve!)

(define s (chai-test:started))

(define (queued) (chai-test:texts "chat-queued"))

(define (queue-is . expected) (chai-test:waiting-for (lambda () (equal? expected (queued))) queued))

(define slow (chai-test:script "slow done" (list (chai-test:tool "bash" "command" "sleep 3"))))

(define (running) (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "· running"))))

(test "M-RET while it works waits for the turn's end, and M-<up> takes it back"
  (chai-test:say! slow)
  (running)
  (test-user:type! "afterwards")
  (test-user:press! "M-RET")
  (queue-is "Follow-up afterwards")
  (test-user:press! "M-<up>")
  (queue-is)
  (chai-test:waiting-for (lambda () (equal? "afterwards" (chai-test:prompt))))
  (test-user:press! "M-RET")
  (queue-is "Follow-up afterwards")
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "You said: afterwards")))
  (chai-test:done s)
  (queue-is))

(test "C-c C-k stops the turn and gives back what waits"
  (chai-test:say! slow)
  (running)
  (chai-test:say! "a steer")
  (queue-is "Steer a steer")
  (test-user:press! "C-c C-k")
  (chai-test:done s)
  (chai-test:waiting-for (lambda () (equal? "a steer" (chai-test:prompt))))
  (queue-is)
  (chat/conversation:set-prompt! s ""))

(define png
  (bytevector 137 80 78 71 13 10 26 10 0 0 0 13 73 72 68 82 0 0 0 1 0 0 0 1 8 6 0 0 0 31 21 196 137 0 0 0 13 73 68 65 84
    120 218 99 252 255 255 63 3 0 5 254 2 254 167 53 107 22 0 0 0 0 73 69 78 68 174 66 96 130))

(test "a pasted picture goes with its message and is shown with it"
  (check-equal? '() (chat-test/pictures:paste! "shot.png" "image/png" png))
  (chai-test:waiting-for (lambda () (pair? (chai-test:texts "chat-attachment"))))
  (chai-test:ask-and-wait! s "see this")
  (chai-test:waiting-for
    (lambda () (let ([messages (test-user:elements (test-user:screen) "chat-user-message")])
                 (pair? (test-user:elements (car (reverse messages)) "chat-pictures"))))))

(test "/name names the session, which Resume and the agents list then say"
  (chai-test:say! "/name Pictures and waiting")
  (chai-test:waiting-for (lambda () (equal? "Pictures and waiting" (chai/client:session-title s))))
  (chai-test:waiting-for (lambda () (let ([a (chat/conversation:agent-of s)]) (and a (equal? "Pictures and waiting" (agents:title a)))))))

(test "a question with choices can be answered from the agents list too"
  (chai-test:say! (chai-test:script "good" (list (chai-test:tool "ask" "question" "Where to?" "choices" (vector "north" "south")))))
  (chai-test:waiting-for (lambda () (let ([a (chat/conversation:agent-of s)]) (and a (eq? (agents:status a) (agents:status-name waiting))))))
  (let-values ([(q asker) (agents:first-question (chat/conversation:agent-of s))])
    (check-equal? 2 (length (agents:question-answers q))))
  (agents:open (chat/conversation:agent-of s))
  (test-user:press! "TAB")
  (test-user:press! "RET")
  (chai-test:done s)
  (chat-test:at! (chat/conversation:buffer s) "ask Where to?")
  (test-user:press! "TAB")
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "north"))))
