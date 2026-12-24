#!tuna
(import (tuna) (test) (test-user) (test-runner) (buffers) (document) (views) (base64) (web) (agents) (chat) (chat branches) (chat conversation) (chat looking) (chat moves)
        (chat pictures) (chat source) (chat-test fake-talks) (chat-test fake-agents) (chat-test fake-trees) (chat-test pictures) (chat-test))

(define home (getenv "HOME"))

(define png chat-test/pictures:png)

(define (texts class) (map test-user:element-text (test-user:elements (test-user:screen) class)))

(define (attached) (texts "chat-attachment"))

(define (said) (texts "chat-user-message"))

(define (line) (texts "chat-place"))

(define (press! keys) (let ([told (chat-test:press! keys)]) (test-user:settle) told))

(define (nodes b kind)
  (let ([found '()])
    (let walk ([node (document:token (buffers:document b) 0)])
      (when (eq? kind (document:node-kind node)) (set! found (cons node found)))
      (unless (document:atom? node)
        (document:for-each-child node (+ (document:node-start node) 1) (- (document:node-end node) 1)
          (lambda (child at) (when (document:node? child) (walk child))))))
    (reverse found)))

(define c (chat-test/fake-talks:start 'echo home))

(define (images) (nodes (chat/conversation:buffer c) 'rich-text:image))

(define (attribute name) (lambda (node) (document:node-attribute node name #f)))

(define (alts) (map (attribute 'alt) (images)))

(define (addresses) (filter values (map (attribute 'src) (images))))

(define (until thunk) (test-runner:wait-until thunk (lambda () (list (attached) (alts) (texts "chat-notice")))) (test-user:settle))

(define (paste! width height) (check-equal? '() (chat-test/pictures:paste! "shot.png" "image/png" (png width height 400))))

(define (sent) (chat-test/fake-talks:talk-sent c))

(define (look content) (cons (chat/source:content-text content) (map chat/source:picture-width (chat/source:content-pictures content))))

(define (draft t) (look (chat/conversation:prompt-content (chat/conversation:buffer t))))

(define (press-button! kind)
  (views:set-point! (chat-test:view) (+ 1 (document:node-start (car (nodes (chat/conversation:buffer c) kind)))))
  (press! "RET"))

(chat/conversation:show! c)

(test "a pasted picture stands above the prompt with its size, is drawn from an address of Tuna's, and is kept with the draft as a file"
  (test-user:type! "look")
  (paste! 640 480)
  (until (lambda () (pair? (addresses))))
  (check-equal? '("640 × 480 · 400 bytes Remove") (map (lambda (t) (substring t (- (string-length t) 28) (string-length t))) (attached)))
  (check (for-all web:published? (addresses)))
  (let ([kept (cdr (assoc (chat-test/fake-talks:talk-session c) (chat-test/fake-agents:echo-drafts)))])
    (check-equal? '("look" 640) (look kept))
    (check-equal? '(("image/png" . 400)) (map (lambda (p) (cons (car p) (bytevector-length (base64->bytevector (cdr p))))) (chat/pictures:encoded (chat/source:content-pictures kept))))))

(test "a button takes one picture out, and M-x chat:remove-picture the last"
  (paste! 30 20)
  (paste! 50 40)
  (press-button! 'chat/conversation:%remove-button)
  (check-equal? '("look" 30 50) (draft c))
  (chat-test:run! chat:remove-picture)
  (check-equal? '("look" 30) (draft c)))

(test "what was sent goes with its pictures and leaves neither in the prompt, nor its address in use"
  (let ([before (addresses)])
    (chat/conversation:show! c)
    (press! "RET")
    (check-equal? '(send "look" 30) (cons (car (car (sent))) (look (cdr (car (sent))))))
    (check-equal? '("") (draft c))
    (check-equal? '(() ()) (list (attached) (filter web:published? before)))))

(test "a picture goes without words"
  (paste! 11 12)
  (press! "RET")
  (check-equal? '("" 11) (look (cdr (car (sent))))))

(test "what the agent refuses comes back with its pictures, before what was put in the prompt since"
  (test-user:type! "refuse")
  (paste! 13 14)
  (press! "RET")
  (check-equal? '("refuse" 13) (draft c))
  (press! "C-a C-k"))

(test "a command of the chat's takes the words and leaves the picture"
  (let ([before (sent)])
    (test-user:type! "/copy")
    (press! "RET")
    (check-equal? '("" 13) (draft c))
    (check-equal? before (sent))))

(test "an agent that takes no images says so by the picture, and nothing is sent"
  (chat-test/fake-agents:takes-pictures "This model takes no images")
  (chat/conversation:changed! c)
  (test-user:settle)
  (let ([before (sent)])
    (check-equal? '("This model takes no images.") (line))
    (check-equal? '("This model takes no images") (press! "RET"))
    (check-equal? '(#t ("" 13)) (list (equal? before (sent)) (draft c))))
  (chat-test/fake-agents:takes-pictures #t))

(test "what is no picture, or too large, is refused whatever it is called"
  (check-equal? '("\"a.png\" is not a PNG, JPEG, GIF or WebP picture") (chat-test/pictures:paste! "a.png" "image/png" (string->utf8 "<svg/>")))
  (check-equal? '("\"b.png\" is too large: 10.0 MB, and 10.0 MB is the most") (chat-test/pictures:paste! "b.png" "image/png" (png 1 1 10000001)))
  (check-equal? '("No handler in this buffer for application/pdf") (chat-test/pictures:paste! "c.pdf" "application/pdf" (png 1 1 40)))
  (check-equal? '("" 13) (draft c)))

(test "a chat killed and opened again has its picture back"
  (let ([session (chat-test/fake-talks:talk-session c)] [address (addresses)])
    (buffers:kill! (chat/conversation:buffer c))
    (test-user:settle)
    (check-equal? '() (filter web:published? address))
    (set! c (chat-test/fake-talks:start 'echo home))
    (chat-test/fake-talks:talk-session-set! c session)
    (chat/conversation:show! c)
    (until (lambda () (pair? (addresses))))
    (check-equal? '("" 13) (draft c))
    (press! "RET")))

(define (base64 width) (chat/pictures:from-base64 (bytevector->base64 (png width 10 100))))

(test "an agent's pictures are drawn from their bytes, those told again as another string once, and what is broken says so"
  (chat-test/fake-talks:add! c 'pictures (list (base64 100) (base64 100) (chat/pictures:from-base64 "?!") (chat/pictures:from-base64 "aGVsbG8=") (chat/pictures:from-kept (chat/source:picture "gone.png" 10 10 100))))
  (until (lambda () (= 2 (length (addresses)))))
  (check-equal? '("Image, 100 × 10" "Image, 100 × 10" "An image that came broken" "An image that is not a PNG, JPEG, GIF or WebP picture" "An image that is no longer there") (alts))
  (check-equal? (car (addresses)) (cadr (addresses))))

(test "the newest fifty are shown, a button shows an older one in place of the oldest, and what the chat draws no more is let go"
  (chat-test/fake-talks:forget-items! c 0)
  (chat-test/fake-talks:add! c 'pictures (map (lambda (n) (base64 (+ n 200))) (iota 52)))
  (until (lambda () (= 50 (length (addresses)))))
  (check-equal? '("Image, not shown beside so many newer ones" "Image, not shown beside so many newer ones" "Image, 202 × 10") (list-head (alts) 3))
  (press-button! 'chat/pictures:%show-button)
  (until (lambda () (string=? "Image, 200 × 10" (car (alts)))))
  (check-equal? '(50 "Image, not shown beside so many newer ones") (list (length (addresses)) (caddr (alts))))
  (let ([before (addresses)])
    (chat-test/fake-talks:forget-items! c 0)
    (test-user:settle)
    (check-equal? '() (filter web:published? before))))

(define (fresh!)
  (chat-test/fake-talks:forget-items! c 0)
  (chat/conversation:set-prompt! c "")
  (chat/conversation:show! c)
  (test-user:settle))

(test "a picture of more than fifty million points is shown nowhere and not taken, however small its file, nor one that says no size"
  (fresh!)
  (check-equal? '("\"a.png\" is too large: 20000 × 20000, and 50 million points are the most") (chat-test/pictures:paste! "a.png" "image/png" (png 20000 20000 100)))
  (check-equal? '("\"b.png\" does not say how large it is") (chat-test/pictures:paste! "b.png" "image/png" (png 0 10 100)))
  (chat-test/fake-talks:add! c 'pictures (list (chat/pictures:from-base64 (bytevector->base64 (png 20000 20000 100)))))
  (until (lambda () (equal? '("An image that is too large: 20000 × 20000, and 50 million points are the most") (alts))))
  (check-equal? '() (addresses)))

(test "large pictures count by their points among those shown at once"
  (fresh!)
  (chat-test/fake-talks:add! c 'pictures (map (lambda (n) (chat/pictures:from-base64 (bytevector->base64 (png (+ 7000 n) 7000 100)))) (iota 8)))
  (until (lambda () (= 6 (length (addresses)))))
  (check-equal? '("Image, not shown beside so many newer ones" "Image, not shown beside so many newer ones" "Image, 7002 × 7000") (list-head (alts) 3)))

(test "a picture whose size its bytes do not tell is not drawn, an SVG among them"
  (fresh!)
  (chat-test/fake-talks:add! c 'pictures (map chat/pictures:from-base64 (map bytevector->base64 (list (png 0 10 100) (string->utf8 "<svg xmlns='http://www.w3.org/2000/svg' width='7' height='5'/>")))))
  (until (lambda () (equal? '("An image that does not say how large it is" "An image that is not a PNG, JPEG, GIF or WebP picture") (alts))))
  (check-equal? '() (addresses)))

(test "a message holds twenty million bytes of pictures, said by the picture and before anything is sent"
  (fresh!)
  (check-equal? '() (chat-test/pictures:paste! "a.png" "image/png" (png 10 10 9900000)))
  (check-equal? '() (chat-test/pictures:paste! "b.png" "image/png" (png 11 10 9900000)))
  (check-equal? '() (line))
  (check-equal? '() (chat-test/pictures:paste! "c.png" "image/png" (png 12 10 9900000)))
  (check-equal? '("A message holds 20.0 MB of images at most, and these are 29.7 MB.") (line))
  (let ([before (sent)])
    (check-equal? '("a message holds 20.0 MB of images at most, and these are 29.7 MB") (press! "RET"))
    (check-equal? '(#t ("" 10 11 12)) (list (equal? before (sent)) (draft c)))))

(define waits '("Your message goes once its image is here; C-g gives it back"))

(test "a picture on its way shows, RET waits for it, and what is typed meanwhile is the next message"
  (fresh!)
  (test-user:type! "what is this?")
  (let ([came! (chat-test/pictures:paste-slowly! "slow.png")] [before (length (sent))])
    (check-equal? '("Image on its way…") (attached))
    (press! "RET")
    (check-equal? (list waits "" before) (list (line) (chat-test:prompt-text c) (length (sent))))
    (test-user:type! "next")
    (check-equal? '("a message waits for its image; C-g gives it back") (press! "RET"))
    (came! (png 90 10 400))
    (until (lambda () (= (+ before 1) (length (sent)))))
    (check-equal? '(("what is this?" 90) ("next") () ()) (list (look (cdr (car (sent)))) (draft c) (line) (attached)))))

(test "C-g gives the message back and gives the picture up, saying so, and a picture that does not come sends nothing"
  (fresh!)
  (test-user:type! "again")
  (let ([came! (chat-test/pictures:paste-slowly! "slow.png")] [before (length (sent))])
    (press! "RET")
    (check (member "The image on its way was given up; paste it again" (press! "C-g")))
    (check-equal? '(("again") () ()) (list (draft c) (line) (attached)))
    (paste! 91 10)
    (let ([lost! (chat-test/pictures:paste-slowly! "lost.png")])
      (press! "RET")
      (chat-test:reports-during (lambda () (lost! #f)))
      (check-equal? (list '("again" 91) '() before) (list (draft c) (line) (length (sent)))))))

(test "a message whose chat is closed while it waits, or before its agent answers, is in the draft of its session"
  (fresh!)
  (test-user:type! "closed")
  (let ([came! (chat-test/pictures:paste-slowly! "slow.png")] [session (chat-test/fake-talks:talk-session c)])
    (press! "RET")
    (buffers:kill! (chat/conversation:buffer c))
    (test-user:settle)
    (came! (png 92 10 400))
    (test-runner:wait-until (lambda () (assoc session (chat-test/fake-agents:echo-drafts))))
    (check-equal? '("closed" 92) (look (cdr (assoc session (chat-test/fake-agents:echo-drafts)))))
    (chat/conversation:put-back! c "refused late")
    (check-equal? '("refused late\nclosed" 92) (look (cdr (assoc session (chat-test/fake-agents:echo-drafts)))))
    (set! c (chat-test/fake-talks:start 'echo home))
    (chat-test/fake-talks:talk-session-set! c session)
    (chat/conversation:show! c)
    (test-user:settle)
    (check-equal? '("refused late\nclosed" 92) (draft c))))

(define t (chat-test/fake-trees:start home))

(define (tree-until thunk) (test-runner:wait-until thunk (lambda () (list (said) (line) (draft t) (texts "chat-notice")))) (test-user:settle))

(define (editing!)
  (tree-until (lambda () (chat/looking:tree t)))
  (chat-test:at! (chat/conversation:buffer t) "Second")
  (press! "e")
  (tree-until (lambda () (chat/looking:look-of t))))

(chat-test/fake-trees:pictures! t "m2" (list (base64 300)))
(chat-test/fake-trees:grow! t `("m1" #f message "First") `("r1" "m1" reply "One" ,(agents:outcome finished)) '("m2" "r1" message "Second")
  `("r2" "m2" reply "Two" ,(agents:outcome cancelled)))
(chat/conversation:show! t)

(test "an edited message brings its picture, and Back gives the draft its own again"
  (test-user:type! "a draft")
  (paste! 40 41)
  (editing!)
  (check-equal? '("Second" 300) (draft t))
  (press! "C-c C-b")
  (check-equal? '("a draft" 40) (draft t)))

(test "a picture given during an edit that is given up stays, after the draft's own"
  (editing!)
  (paste! 70 71)
  (press! "C-c C-b")
  (check-equal? '("a draft" 40 70) (draft t))
  (chat-test:run! chat:remove-picture))

(test "an edit goes with its pictures and the draft has its own back; one refused comes before the draft, and neither loses any"
  (editing!)
  (test-user:type! " again")
  (paste! 60 61)
  (chat-test/fake-trees:refuse-next! t "no")
  (press! "RET")
  (tree-until (lambda () (not (chat/moves:move-of t))))
  (check-equal? '("Second again" 300 60) (draft t))
  (press! "RET")
  (tree-until (lambda () (null? (line))))
  (check-equal? '(("Second again" 300 60) ("a draft" 40))
    (list (look (caddr (assq 'send (map (lambda (l) (cons (car l) l)) (chat-test/fake-trees:log! t))))) (draft t))))

(test "a message that waits for its picture is not sent to another place than the one it was meant for"
  (chat/conversation:set-prompt! t "")
  (editing!)
  (test-user:type! " later")
  (let ([came! (chat-test/pictures:paste-slowly! "slow.png")])
    (press! "RET")
    (press! "C-c C-b")
    (check-equal? waits (line))
    (check (member "nothing was sent, as the chat has moved to another place since" (chat-test:reports-during (lambda () (came! (png 95 10 400)) (tree-until (lambda () (null? (line))))))))
    (tree-until (lambda () (equal? 95 (car (last-pair (draft t))))))
    (check-equal? '() (filter (lambda (l) (eq? 'send (car l))) (chat-test/fake-trees:log! t)))))
