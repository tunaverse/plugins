#!tuna
(import (tuna) (test) (test-user) (test-runner) (buffers) (views) (chat) (chat source) (chat conversation) (acp client) (acp) (acp-test) (acp-test fake)
        (chat-test) (acp-test chat))

(define home (getenv "HOME"))

(define s (acp-test/chat:shown home))

(define (prompt-requests) (length (acp-test/chat:requests s "session/prompt")))

(define (in-prompt?) (= (views:point (chat-test:view)) (chat/conversation:prompt-end s)))

(define (working) (test-runner:wait-until (lambda () (eq? 'working (acp/client:session-activity s)))))

(define (reply-shown text) (test-runner:wait-until (lambda () (member (list 'reply text) (acp-test:transcript s)))))

(define (idle)
  (acp-test:idle s)
  (test-user:settle))

(define (send! text)
  (test-user:type! text)
  (test-user:press! "RET"))

(test "RET sends the prompt: the turn starts, your message shows, the reply streams in as Markdown, and point stays in the prompt"
  (send! "(say \"m1\" \"A **bold** reply\") (gate \"first\")")
  (working)
  (reply-shown "A **bold** reply")
  (test-user:settle)
  (check-equal? '("(say \"m1\" \"A bold reply\") (gate \"first\")") (acp-test/chat:texts "chat-user-message"))
  (check-equal? '("A bold reply") (acp-test/chat:texts "chat-reply"))
  (check (pair? (test-user:elements (car (acp-test/chat:elements "chat-reply")) "rich-text-strong")))
  (check (in-prompt?))
  (check-equal? "Fake · Default · Manual · working" (acp-test/chat:status)))

(test "RET while the agent works sends the text at once, shown in the queue tagged Steer until the prompt before it is answered, then as your message with its reply below"
  (let ([before (prompt-requests)])
    (send! "(say \"m2\" \"Second\")")
    (test-runner:wait-until (lambda () (= (+ before 1) (prompt-requests))))
    (test-user:settle)
    (check-equal? '("Steer (say \"m2\" \"Second\")") (acp-test/chat:texts "chat-queued"))
    (check-equal? "Fake · Default · Manual · working · 1 queued" (acp-test/chat:status))
    (acp-test/fake:open-gate! "first")
    (idle)
    (check-equal? '() (acp-test/chat:texts "chat-queued"))
    (check-equal? '("A bold reply" "Second") (acp-test/chat:texts "chat-reply"))
    (check-equal? 2 (length (acp-test/chat:texts "chat-user-message")))))

(test "M-RET holds the text for the turn's end, tagged Follow-up, and sends it as its own turn after the running one"
  (send! "(say \"m3\" \"Third\") (gate \"third\")")
  (reply-shown "Third")
  (let ([before (prompt-requests)])
    (test-user:type! "(say \"m4\" \"Fourth\")")
    (test-user:press! "M-RET")
    (test-user:settle)
    (check-equal? '("Follow-up (say \"m4\" \"Fourth\")") (acp-test/chat:texts "chat-queued"))
    (check-equal? before (prompt-requests))
    (acp-test/fake:open-gate! "third")
    (test-runner:wait-until (lambda () (member '(reply "Fourth") (acp-test:transcript s))))
    (idle)
    (check-equal? (+ before 1) (prompt-requests))))

(test "C-RET while the agent works steers: the text goes with the steering request, shows as your message at once, and held follow-ups stay held"
  (send! "(say \"m5\" \"Long\") (gate \"steered\") (say \"m5\" \" never\")")
  (reply-shown "Long")
  (test-user:type! "held")
  (test-user:press! "M-RET")
  (test-user:type! "(say \"m6\" \"Steered\") (gate \"after-steer\")")
  (test-user:press! "C-RET")
  (test-runner:wait-until (lambda () (pair? (acp-test/chat:requests s "_session/steering"))))
  (let ([params (cdr (assoc "params" (car (acp-test/chat:requests s "_session/steering"))))])
    (check-equal? '(("steering" ("idleBehavior" . "promptRequired"))) (cdr (assoc "_meta" params))))
  (test-runner:wait-until (lambda () (member '(user "(say \"m6\" \"Steered\") (gate \"after-steer\")") (acp-test:transcript s))))
  (test-user:settle)
  (check-equal? '("Follow-up held") (acp-test/chat:texts "chat-queued")))

(test "M-<up> brings the follow-ups back to the prompt, and texts the agent already has stay with it"
  (send! "(say \"m7\" \"Queued\")")
  (test-user:settle)
  (check-equal? '("Steer (say \"m7\" \"Queued\")" "Follow-up held") (acp-test/chat:texts "chat-queued"))
  (test-user:press! "M-<up>")
  (test-user:settle)
  (check-equal? "held" (chat-test:prompt-text s))
  (check-equal? '("Steer (say \"m7\" \"Queued\")") (acp-test/chat:texts "chat-queued"))
  (chat/conversation:set-prompt! s "")
  (acp-test/fake:open-gate! "after-steer")
  (reply-shown "Queued")
  (idle))

(test "a steering request the agent refuses brings the text back, with a notice giving the agent's reason"
  (send! "(say \"m7\" \"Busy\") (gate \"refused\")")
  (reply-shown "Busy")
  (test-user:type! "(fail -32603 \"Steering failed\")")
  (test-user:press! "C-RET")
  (test-runner:wait-until (lambda () (member '("warning" "Fake refused the prompt: Steering failed") (acp-test/chat:notices))))
  (check-equal? "(fail -32603 \"Steering failed\")" (chat-test:prompt-text s))
  (chat/conversation:set-prompt! s "")
  (acp-test/fake:open-gate! "refused")
  (idle))

(test "a thought shows unfolded while it is written and folded once the reply goes on"
  (send! "(think \"m8\" \"Pondering\") (gate \"thought\") (say \"m8\" \"Answer\")")
  (test-runner:wait-until (lambda () (member '(thought "Pondering") (acp-test:transcript s))))
  (test-user:settle)
  (check-equal? '(#t) (acp-test/chat:opens "chat-thinking"))
  (check-equal? '("Thinking…Pondering") (acp-test/chat:texts "chat-thinking"))
  (acp-test/fake:open-gate! "thought")
  (idle)
  (check-equal? '(#f) (acp-test/chat:opens "chat-thinking"))
  (check-equal? '("Thinking") (acp-test/chat:texts "chat-thinking")))

(test "a reply's text after a tool call is an item of its own below the call, and the turn's end-turn stop is on the reply that ended it"
  (send! "(say \"m9\" \"Before\") (tool \"x1\" \"Read a.txt\" \"read\") (done \"x1\") (say \"m9\" \"After\")")
  (idle)
  (let ([b (chat/conversation:buffer s)])
    (check (< (acp-test/chat:last-position-of b "Before") (acp-test/chat:last-position-of b "Read a.txt")
              (acp-test/chat:last-position-of b "After"))))
  (check-equal? (acp/client:stop end-turn) (acp/client:session-last-stop s))
  (let ([replies (acp-test/chat:elements "chat-reply")])
    (check-equal? '(#f "end-turn")
      (map (lambda (e) (test-user:element-attribute e "data-stop")) (list-tail replies (- (length replies) 2))))))

(test "the status shows the share of context used and the cost; the agent's title for the session leaves the buffer's name"
  (let ([name (buffers:name (chat/conversation:buffer s))])
    (send! "(usage 25284 1000000 0.41) (title \"Notes\")")
    (idle)
    (check-equal? "Fake · Default · Manual · idle · 3% · $0.41" (acp-test/chat:status))
    (check-equal? "Notes" (acp/client:session-title s))
    (check-equal? name (buffers:name (chat/conversation:buffer s)))))

(test "the agent's commands are the chat's, and a prompt starting with / goes to the agent as text"
  (check-equal? '(("compact" . "Compact the session") ("review" . "Review the changes"))
    (map (lambda (c) (cons (chat/source:slash-command-name c) (chat/source:slash-command-description c))) (acp:commands s)))
  (send! "/review now")
  (idle)
  (check-equal? '(("type" . "text") ("text" . "/review now"))
    (vector-ref (cdr (assoc "prompt" (cdr (assoc "params" (car (reverse (acp-test/chat:requests s "session/prompt"))))))) 0)))

(test "C-c C-k ends the turn as cancelled: a waiting permission is answered cancelled, the reply keeps what arrived, a notice says so, and the queue comes back to the prompt"
  (send! "(say \"m10\" \"Partial\") (tool \"t1\" \"Edit notes.txt\" \"edit\") (ask \"t1\") (gate \"never\")")
  (acp-test:permission s "t1")
  (send! "steered text")
  (test-user:type! "held text")
  (test-user:press! "M-RET")
  (test-user:press! "C-c C-k")
  (test-runner:wait-until (lambda () (equal? "steered text\nheld text" (chat-test:prompt-text s))))
  (idle)
  (check-equal? (acp/client:stop cancelled) (acp/client:session-last-stop s))
  (check-equal? "Partial" (car (reverse (acp-test/chat:texts "chat-reply"))))
  (check-equal? "cancelled" (test-user:element-attribute (car (reverse (acp-test/chat:elements "chat-reply"))) "data-stop"))
  (check-equal? '("info" "Cancelled") (car (reverse (acp-test/chat:notices))))
  (check-equal? '("t1 cancelled") (acp-test/fake:answers (acp-test:agent-pid s)))
  (chat/conversation:set-prompt! s ""))

(test "C-c C-k while the agent is idle says so"
  (acp-test/chat:to-prompt! s)
  (check-equal? '("Fake is not working") (chat-test:press! "C-c C-k")))

(test "a prompt the agent answers with an error comes back to the prompt, a notice gives the error, and the last stop is error"
  (send! "(fail -32603 \"Internal error: overloaded\")")
  (test-runner:wait-until (lambda () (equal? "(fail -32603 \"Internal error: overloaded\")" (chat-test:prompt-text s))))
  (idle)
  (check-equal? (acp/client:stop error) (acp/client:session-last-stop s))
  (check-equal? '("error" "Internal error: overloaded") (car (reverse (acp-test/chat:notices))))
  (chat/conversation:set-prompt! s ""))

(acp-test/chat:define-agent! 'plain "Plain" '("ACP_FAKE_PLAIN" . "1"))

(define p (acp/client:start 'plain home))

(acp-test:idle p)

(chat/conversation:show! p)

(test "an agent that takes no prompt into a running turn gets RET's text at the turn's end, as a follow-up, and C-RET is refused with the text kept"
  (send! "(say \"p1\" \"Busy\") (gate \"plain\")")
  (test-runner:wait-until (lambda () (member '(reply "Busy") (acp-test:transcript p))))
  (send! "(say \"p2\" \"Later\")")
  (test-user:settle)
  (check-equal? '("Follow-up (say \"p2\" \"Later\")") (acp-test/chat:texts "chat-queued"))
  (check-equal? 1 (length (acp-test/chat:requests p "session/prompt")))
  (test-user:type! "now")
  (test-user:press! "C-RET")
  (test-user:settle)
  (check-equal? '("warning" "Plain takes no text into a running turn") (car (reverse (acp-test/chat:notices))))
  (check-equal? "now" (chat-test:prompt-text p))
  (acp-test/fake:open-gate! "plain")
  (test-runner:wait-until (lambda () (member '(reply "Later") (acp-test:transcript p))))
  (acp-test:idle p))

(test "a message of yours to the agent shows the lines you typed"
  (chat/conversation:show! s)
  (chat/conversation:set-prompt! s "(say \"m0\" \"typed\")\n(say \"m00\" \"lines\")")
  (test-user:press! "RET")
  (idle)
  (check-equal? '("(say \"m0\" \"typed\")" "(say \"m00\" \"lines\")")
    (map test-user:element-text (test-user:elements (car (reverse (acp-test/chat:elements "chat-user-message"))) "line"))))
