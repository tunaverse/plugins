#!tuna
(import (tuna) (test) (test-user) (test-runner) (buffers) (document) (views) (base64) (pi client) (chat) (chat conversation) (chat looking) (chat source) (pi)
        (test-pi) (chat-test pictures) (pi-test chat))

(define home (getenv "HOME"))

(define (png width) (chat-test/pictures:png width 10 300))

(define (data width) (bytevector->base64 (png width)))

(define (image width) (list '("type" . "image") (cons "data" (data width)) '("mimeType" . "image/png")))

(define (message role text . widths)
  (list (cons "role" role) (cons "content" (list->vector (cons (test-pi:text-block text) (map image widths))))))

(test-pi:save-session! "pictures"
  (list (test-pi:entry "m1" #f (message "user" "Look" 100))
        (test-pi:entry "r1" "m1" (test-pi:assistant-message "toolUse" (test-pi:tool-block "t1" "read" '(("path" . "a.png")))))
        (test-pi:entry "t1" "r1" (append '(("toolCallId" . "t1") ("toolName" . "read") ("isError" . #f)) (message "toolResult" "Read image file" 200)))
        (test-pi:entry "r2" "t1" (test-pi:assistant-message "stop" (test-pi:text-block "Nice")))))

(define chat (pi-test/chat:started home "pictures"))

(define f (pi-test/chat:fake chat))

(define ref pi-test/chat:ref)

(define (alts)
  (let ([doc (buffers:document (chat/conversation:buffer chat))] [found '()])
    (let walk ([node (document:token doc 0)])
      (when (eq? 'rich-text:image (document:node-kind node)) (set! found (cons (document:node-attribute node 'alt #f) found)))
      (unless (document:atom? node)
        (document:for-each-child node (+ (document:node-start node) 1) (- (document:node-end node) 1)
          (lambda (child at) (when (document:node? child) (walk child))))))
    (reverse found)))

(define (until thunk)
  (test-runner:wait-until thunk (lambda () (list (alts) (pi-test/chat:prompt-text chat) (pi-test/chat:texts "chat-notice"))))
  (test-user:settle))

(define (draft)
  (let ([content (chat/conversation:prompt-content (chat/conversation:buffer chat))])
    (cons (chat/source:content-text content) (map chat/source:picture-width (chat/source:content-pictures content)))))

(define (paste! width) (check-equal? '() (chat-test/pictures:paste! "shot.png" "image/png" (png width))))

(define (images-of request) (map (lambda (i) (map (lambda (key) (ref i key)) '("type" "mimeType" "data"))) (vector->list (or (ref request "images") '#()))))

(chat/conversation:show! chat)

(test "what you sent and what a tool read are drawn, the tool's in its call, which stands open for it"
  (until (lambda () (equal? '("Image, 100 × 10" "Image, 200 × 10") (alts))))
  (check-equal? '("read a.png · 1 image") (pi-test/chat:texts "chat-header")))

(test "a picture goes to Pi as base64 with the type its bytes have"
  (test-user:type! "This")
  (paste! 30)
  (test-pi:hold! f "prompt")
  (test-user:press! "RET")
  (let ([r (test-pi:take-held! f "prompt")])
    (check-equal? (list "This" (list (list "image" "image/png" (data 30)))) (list (ref r "message") (images-of r)))
    (test-pi:respond! f r '(("disposition" . "started"))))
  (test-pi:answer! f "prompt" #f))

(define (queue! . texts) (test-pi:say! f (test-pi:event "queue_update" (cons "steering" (list->vector texts)) '("followUp" . #()))))

(test "Pi gives back the words of its queue, and the chat the pictures that went with them"
  (test-pi:say! f (test-pi:event "agent_start"))
  (test-pi:answer! f "prompt" (lambda (r) '(("disposition" . "queued"))))
  (test-runner:wait-until (lambda () (pi/client:chat-working? chat)))
  (test-user:type! "with")
  (paste! 40)
  (test-user:press! "RET")
  (test-pi:say! f (test-pi:event "queue_update" '("steering" . #("without" "with")) '("followUp" . #())))
  (until (lambda () (equal? '("Steer without" "Steer with [1 image]") (pi-test/chat:texts "chat-queued"))))
  (test-pi:answer! f "clear_queue" (lambda (r) '(("steering" . #("without" "with")) ("followUp" . #()))))
  (test-user:press! "M-<up>")
  (until (lambda () (equal? '("without\nwith" 40) (draft))))
  (chat/conversation:set-prompt! chat "")
  (paste! 41)
  (test-user:press! "RET")
  (queue! "")
  (until (lambda () (equal? '("Steer [1 image]") (pi-test/chat:texts "chat-queued"))))
  (queue!)
  (paste! 42)
  (test-user:press! "RET")
  (queue! "")
  (until (lambda () (equal? '("Steer [1 image]") (pi-test/chat:texts "chat-queued"))))
  (test-pi:answer! f "clear_queue" (lambda (r) '(("steering" . #("")) ("followUp" . #()))))
  (test-user:press! "M-<up>")
  (until (lambda () (equal? '("" 42) (draft))))
  (chat/conversation:set-prompt! chat "")
  (test-pi:answer! f "prompt" #f)
  (test-pi:say! f (test-pi:event "queue_update" '("steering" . #()) '("followUp" . #())) (test-pi:event "agent_settled" '("aborted" . #f)))
  (until (lambda () (not (pi/client:chat-working? chat)))))

(test "an edited message brings its pictures, and so does a fork before it"
  (until (lambda () (chat/looking:tree chat)))
  (pi-test/chat:at! chat "Look")
  (test-user:press! "e")
  (until (lambda () (equal? '("Look" 100) (draft))))
  (test-user:press! "C-c C-b")
  (test-pi:answer! f "fork" (lambda (r) '(("text" . "Look") ("cancelled" . #f))))
  (pi-test/chat:at! chat "Look")
  (test-user:press! "f")
  (until (lambda () (equal? '("Look" 100) (draft)))))

(test "a model that takes no images is named, and nothing goes to Pi"
  (test-pi:set-state! f '(("model" . (("id" . "blind") ("name" . "Blind") ("provider" . "p") ("contextWindow" . 1000) ("reasoning" . #f) ("input" . #("text"))))))
  (test-pi:say! f (test-pi:event "agent_settled" '("aborted" . #f)))
  (until (lambda () (equal? '("Blind takes no images.") (pi-test/chat:texts "chat-place"))))
  (test-user:press! "M->")
  (let ([before (length (test-pi:requests f))])
    (check-equal? '("Blind takes no images") (pi-test/chat:press! "RET"))
    (check-equal? '(0 ("Look" 100)) (list (- (length (test-pi:requests f)) before) (draft)))))

(test "what a Pi that ends had queued comes back to the prompt, with its pictures"
  (test-pi:set-state! f '())
  (test-pi:say! f (test-pi:event "agent_settled" '("aborted" . #f)))
  (until (lambda () (equal? "Fake Model" (pi/client:model-name (pi/client:chat-model chat)))))
  (test-pi:set-state! f '(("isStreaming" . #t)))
  (chat/conversation:set-prompt! chat "")
  (test-pi:say! f (test-pi:event "agent_start"))
  (test-runner:wait-until (lambda () (pi/client:chat-working? chat)))
  (test-pi:answer! f "prompt" (lambda (r) '(("disposition" . "queued"))))
  (test-user:type! "queued")
  (paste! 43)
  (test-user:press! "RET")
  (queue! "queued")
  (until (lambda () (equal? '("Steer queued [1 image]") (pi-test/chat:texts "chat-queued"))))
  (test-pi:exit! f 1 "gone")
  (until (lambda () (equal? '("queued" 43) (draft)))))
