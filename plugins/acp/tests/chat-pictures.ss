#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (buffers) (document) (views) (base64) (web) (chat) (chat conversation) (chat source) (acp client) (acp)
        (acp-test) (acp-test fake) (chat-test) (chat-test pictures) (acp-test chat))

(define home (getenv "HOME"))

(define s (acp-test/chat:shown home))

(define (png width) (chat-test/pictures:png width 10 300))

(define (data width) (bytevector->base64 (png width)))

(define (block width) (list '("type" . "image") '("mimeType" . "image/gif") (cons "data" (data width))))

(define (nodes kind)
  (let ([doc (buffers:document (chat/conversation:buffer s))] [found '()])
    (let walk ([node (document:token doc 0)])
      (when (eq? kind (document:node-kind node)) (set! found (cons node found)))
      (unless (document:atom? node)
        (document:for-each-child node (+ (document:node-start node) 1) (- (document:node-end node) 1)
          (lambda (child at) (when (document:node? child) (walk child))))))
    (reverse found)))

(define (alts) (map (lambda (node) (document:node-attribute node 'alt #f)) (nodes 'rich-text:image)))

(define (until thunk)
  (test-runner:wait-until thunk (lambda () (list (alts) (draft) (acp-test/chat:texts "chat-notice") (acp-test/chat:texts "chat-queued"))))
  (test-user:settle))

(define (draft)
  (let ([content (chat/conversation:prompt-content (chat/conversation:buffer s))])
    (cons (chat/source:content-text content) (map chat/source:picture-width (chat/source:content-pictures content)))))

(define (paste! width) (check-equal? '() (chat-test/pictures:paste! "shot.png" "image/png" (png width))))

(define (last-prompt)
  (let ([ref (lambda (object key) (cdr (assoc key object)))])
    (vector->list (ref (ref (car (reverse (acp-test/chat:requests s "session/prompt"))) "params") "prompt"))))

(test "a picture goes to the agent after the words, as base64 with the type its bytes have, and stands in your message"
  (test-user:type! "Look")
  (paste! 30)
  (test-user:press! "RET")
  (acp-test:idle s)
  (until (lambda () (equal? '("Image, 30 × 10") (alts))))
  (check-equal? (list '(("type" . "text") ("text" . "Look")) (list '("type" . "image") '("mimeType" . "image/png") (cons "data" (data 30)))) (last-prompt))
  (check-equal? '("") (draft)))

(test "a picture alone goes without empty words"
  (paste! 31)
  (test-user:press! "RET")
  (acp-test:idle s)
  (check-equal? 1 (length (last-prompt))))

(test "what the agent says and what its tool gives are drawn, and an address in its words is drawn as an address"
  (test-user:type!
    (format "~{~s ~}"
      (list '(say "m1" "Here ")
            (list 'update (list '("sessionUpdate" . "agent_message_chunk") '("messageId" . "m1") (cons "content" (block 40))))
            '(tool "t1" "Read a.png" "read")
            (list 'update (list '("sessionUpdate" . "tool_call_update") '("toolCallId" . "t1") '("status" . "completed")
                            (cons "content" (vector (list '("type" . "content") (cons "content" (block 41)))))))
            '(update (("sessionUpdate" . "agent_message_chunk") ("messageId" . "m2")
                      ("content" . (("type" . "image") ("mimeType" . "image/png") ("data" . "") ("uri" . "https://example.com/a.png"))))))))
  (test-user:press! "RET")
  (acp-test:idle s)
  (until (lambda () (equal? '("Image, 30 × 10" "Image, 31 × 10" "Image, 40 × 10" "Image, 41 × 10") (alts))))
  (check-equal? '("Read a.png · 1 image") (acp-test/chat:texts "chat-header"))
  (check-equal? "https://example.com/a.png" (car (reverse (acp-test/chat:texts "chat-reply")))))

(test "a queued message is taken back with its pictures, and one stopped with the turn too"
  (test-user:type! "(say \"m3\" \"Busy\") (gate \"never\")")
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (eq? 'working (acp/client:session-activity s))))
  (test-user:type! "later")
  (paste! 50)
  (test-user:press! "M-RET")
  (until (lambda () (equal? '("Follow-up later [1 image]") (acp-test/chat:texts "chat-queued"))))
  (check-equal? '("") (draft))
  (test-user:press! "M-<up>")
  (check-equal? '("later" 50) (draft))
  (test-user:press! "RET")
  (test-user:press! "C-c C-k")
  (acp-test:idle s)
  (until (lambda () (equal? '("later" 50) (draft)))))

(test "what the agent answers with an error comes back with its pictures"
  (chat/conversation:set-prompt! s "")
  (test-user:type! "(fail -32000 \"too large\")")
  (paste! 51)
  (test-user:press! "RET")
  (until (lambda () (equal? '("(fail -32000 \"too large\")" 51) (draft))))
  (chat/conversation:set-prompt! s ""))

(test "a session opened again draws what was sent, and a fork before a message brings its pictures"
  (let ([id (acp/client:session-id s)])
    (chat/conversation:end! s)
    (set! s (acp/client:start 'fake home id))
    (chat/conversation:show! s)
    (acp-test:idle s)
    (until (lambda () (equal? '("Image, 30 × 10" "Image, 31 × 10" "Image, 40 × 10" "Image, 41 × 10" "Image, 51 × 10") (alts))))
    (views:set-point! (chat-test:view) (+ 2 (document:node-start (car (last-pair (nodes 'chat/drawing:user-message))))))
    (check-equal? '("Fake cannot take back what was said; f goes on before this message in a new chat") (chat-test:press! "e"))
    (test-user:press! "f")
    (test-runner:wait-until (lambda () (not (eq? s (chat-test:current)))))
    (set! s (chat-test:current))
    (until (lambda () (equal? '("(fail -32000 \"too large\")" 51) (draft))))))

(test "an agent that takes no images says so, and nothing goes to it"
  (acp-test/chat:define-agent! 'blind "Blind" '("ACP_FAKE_BLIND" . "1"))
  (options:set! acp:agent 'blind)
  (set! s (acp/client:start 'blind home))
  (chat/conversation:show! s)
  (acp-test:idle s)
  (paste! 60)
  (check-equal? '("Blind takes no images.") (acp-test/chat:texts "chat-place"))
  (check-equal? '("Blind takes no images") (chat-test:press! "RET"))
  (check-equal? '(("" 60) ()) (list (draft) (acp-test/chat:requests s "session/prompt"))))

(test "what waited for an agent that ends comes back to the prompt, with its pictures"
  (options:set! acp:agent 'fake)
  (set! s (acp/client:start 'fake home))
  (chat/conversation:show! s)
  (acp-test:idle s)
  (test-user:type! "(say \"m9\" \"Busy\") (gate \"end\") (exit 3 \"gone\")")
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (eq? 'working (acp/client:session-activity s))))
  (test-user:type! "one")
  (paste! 70)
  (test-user:press! "RET")
  (test-user:type! "two")
  (paste! 71)
  (test-user:press! "M-RET")
  (until (lambda () (= 2 (length (acp-test/chat:texts "chat-queued")))))
  (acp-test/fake:open-gate! "end")
  (until (lambda () (equal? '("one\ntwo" 70 71) (draft)))))
