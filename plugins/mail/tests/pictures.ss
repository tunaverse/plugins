#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (buffers) (document) (views) (layout) (options) (tables) (web) (echo-area)
        (web-test http) (mail) (mail store) (mail sync) (mail list) (mail view) (mail-test maildir) (mail-test memory) (mail-test pictures)
        (mail-test screens))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(options:set! mail/sync:command #f)
(web-test/http:use-url! (lambda () (web:url)))
(test-runner:wait-until (lambda () (web:url)))

(define now (time-second (current-time)))

(define (add! id hours flags body . headers)
  (mail-test/maildir:add-message! "purelymail/Lists"
    (mail-test/pictures:bytes "From: Ann <ann@example.net>\nTo: jay@example.org\nSubject: " id "\nMessage-ID: <" id ">\nDate: "
      (mail-test/screens:date-at (- now (* 3600 hours))) "\n" (apply string-append (map (lambda (h) (string-append h "\n")) headers))
      "MIME-Version: 1.0\n" body)
    flags))

(define part mail-test/pictures:part)
(define multipart mail-test/pictures:multipart)
(define png mail-test/pictures:png-start)

(define (page . html) (part "text/html; charset=utf-8" (apply string-append html)))

(define (alternative html . others) (multipart "alternative" (part "text/plain" "the plain text") (apply multipart "related" html others)))

(define all (mail/list:show! "lists" "folder:purelymail/Lists" #f))

(define (show! id)
  (mail/view:show! (car (mail/store:search (format "id:~a" id) 1 #f)) all (lambda (b) (layout:switch-to-buffer b) (mail-test/screens:view))))

(define (open! id)
  (show! id)
  (test-user:settle)
  (mail-test/screens:shown))

(define (nodes b kind)
  (let ([found '()])
    (let walk ([node (document:token (buffers:document b) 0)])
      (when (eq? kind (document:node-kind node)) (set! found (cons node found)))
      (unless (document:atom? node)
        (document:for-each-child node (+ (document:node-start node) 1) (- (document:node-end node) 1)
          (lambda (child at) (when (document:node? child) (walk child))))))
    (reverse found)))

(define (images b) (nodes b 'rich-text:image))

(define (attribute name) (lambda (node) (document:node-attribute node name #f)))

(define (paths b) (filter values (map (attribute 'src) (images b))))

(define (look b) (map (lambda (node) (map (lambda (name) ((attribute name) node)) '(alt width height))) (images b)))

(define (buttons) (map test-user:element-text (mail-test/screens:elements "ui-button")))

(define (shows? part) (mail-test/maildir:contains? (mail-test/screens:text-of (mail-test/screens:shown)) part))

(define (goto-button! name)
  (let ([b (mail-test/screens:shown)])
    (views:set-point! (mail-test/screens:view)
      (+ 1 (document:node-start
             (find (lambda (n) (mail-test/maildir:contains? (buffers:text-between (buffers:document b) (document:node-start n) (document:node-end n)) name))
                   (nodes b 'mail/view:%file)))))))

(define published '())

(define (note-published next . arguments) (let ([path (apply next arguments)]) (set! published (cons path published)) path))

(advice-add! web:publish! note-published)

(define (published-during thunk) (set! published '()) (thunk) (reverse published))

(define (still-served) (filter web:published? published))

(add! "places" 1 "S"
  (alternative
    (page "<p>One: <img src='cid:one@x' alt='the first'></p><p>Two: <img src='CID:t%77o@x' width=300></p>"
          "<p>Again: <img src='cid:one@x' height=10></p><p>None: <img src='cid:nobody@x' alt='nothing here'></p>")
    (part "image/png" (png 60 40 100) "Content-ID: <one@x>" "Content-Disposition: inline; filename=one.png")
    (part "application/octet-stream" (png 600 200 100) "Content-ID: two@x" "Content-Disposition: attachment; filename=two.png")))

(mail/store:index!)

(test "a picture sent in the message is in its place, with the room its bytes and the page ask for, and is no button; one that names no part is its description"
  (let ([b (open! "places")])
    (check-equal? '(("the first" 60 40) ("two.png" 300 100) ("one.png" 15 10) ("nothing here" #f #f)) (look b))
    (check-equal? '() (buttons))
    (check-equal? 3 (length (paths b)))
    (check-equal? (car (paths b)) (caddr (paths b)))
    (let ([answer (web-test/http:get (car (paths b)))])
      (check-equal? '(200 "image/png") (list (web-test/http:status answer) (web-test/http:header answer "content-type"))))))

(test "a picture whose type the message does not give has the type its bytes tell"
  (check-equal? "image/png" (web-test/http:header (web-test/http:get (cadr (paths (mail-test/screens:shown)))) "content-type")))

(test "a refresh publishes nothing, and what is on screen keeps its pictures' paths"
  (let ([before (paths (mail-test/screens:shown))])
    (check-equal? '() (published-during (lambda () (mail/view:refresh! (mail-test/screens:shown)) (test-user:press! "g") (test-user:settle))))
    (check-equal? before (paths (mail-test/screens:shown)))))

(test "in the plain form a picture is above the buttons, and one of no picture's type is a button alone and is no longer served"
  (let ([before (paths (mail-test/screens:shown))])
    (check-equal? '()
      (published-during (lambda () (test-user:press! "h") (mail-test/screens:press-until! "h" (lambda () (shows? "the plain text"))))))
    (check-equal? '(("one.png" 60 40)) (look (mail-test/screens:shown)))
    (check-equal? '("one.png  100 B" "two.png  100 B") (buttons))
    (check-equal? '(#t #f) (map web:published? (list (car before) (cadr before))))
    (mail-test/screens:press-until! "h" (lambda () (shows? "Two: ")))
    (check-equal? (car before) (car (paths (mail-test/screens:shown))))))

(add! "attached" 1 "S"
  (multipart "mixed" (part "text/plain" "Love, Mum")
    (part "image/jpeg" (png 4000 3000 100) "Content-Disposition: attachment; filename=sunday.jpg")
    (part "application/pdf" "%PDF" "Content-Disposition: attachment; filename=a.pdf")
    (part "image/png" "no picture at all" "Content-Disposition: inline; filename=broken.png")))

(define (enclosed . parts) (mail-test/pictures:bytes "Content-Type: message/rfc822\n\nFrom: Bo <bo@example.net>\nSubject: inner\nMIME-Version: 1.0\n" (apply multipart "related" parts)))

(add! "same-id" 1 "S"
  (multipart "mixed"
    (multipart "related" (page "<p>outer <img src='cid:logo'></p>") (part "image/png" (png 11 11 50) "Content-ID: <logo>"))
    (enclosed (page "<p>inner <img src='cid:logo'> <img src='cid:outer-only' alt=missing></p>") (part "image/png" (png 22 22 50) "Content-ID: <logo>"))
    (part "image/png" (png 33 33 50) "Content-ID: <outer-only>" "Content-Disposition: attachment; filename=third.png")))

(mail/store:index!)

(test "an attached picture shows above the buttons and is one, and one whose bytes do not tell its size is a button alone"
  (let ([b (open! "attached")])
    (check-equal? '(("sunday.jpg" 4000 3000)) (look b))
    (check-equal? 1 (length (paths b)))
    (check-equal? '("sunday.jpg  100 B" "a.pdf  4 B" "broken.png  17 B") (buttons))))

(test "a message inside a message shows its own pictures, whatever ids the one around it has given"
  (check-equal? '(("image/png" 11 11) ("image/png" 22 22) ("missing" #f #f) ("third.png" 33 33)) (look (open! "same-id")))
  (check-equal? '("third.png  50 B") (buttons)))

(add! "names-files" 1 "S"
  (multipart "related" (page "<p>hello <img src='cid:doc' alt='a file'> <img src='cid:words'> <img src='cid:photo' alt='a photo'></p>")
    (part "application/pdf" "%PDF-1.4" "Content-ID: <doc>" "Content-Disposition: attachment; filename=contract.pdf")
    (part "application/octet-stream" "odd words" "Content-ID: <words>" "Content-Disposition: attachment; filename=words.doc")
    (part "image/png" (png 11 11 50) "Content-ID: <photo>" "Content-Disposition: inline; filename=photo.png")))
(add! "names-files-reply" 0 "S" (part "text/plain" "the newest") "References: <names-files>")
(mail/store:index!)

(test "a file that is no picture keeps its button when the page names it as one, and a folded message keeps all of them"
  (open! "names-files")
  (check-equal? '(("a file  8 B" #f #f) ("words.doc  9 B" #f #f) ("a photo" 11 11)) (look (mail-test/screens:shown)))
  (check-equal? '("contract.pdf  8 B" "words.doc  9 B") (buttons))
  (goto-button! "contract.pdf")
  (check-equal? "contract.pdf" (mail/store:part-file-name (mail/view:file-at (mail-test/screens:view))))
  (buffers:kill! (mail-test/screens:shown))
  (open! "names-files-reply")
  (check-equal? 3 (length (nodes (mail-test/screens:shown) 'mail/view:%file))))

(define (buttons-in b) (nodes b 'mail/view:%file))

(define (reads-during bytes-of thunk)
  (let ([reads 0])
    (define (count next message part) (set! reads (+ reads 1)) (bytes-of next message part))
    (advice-add! mail/store:part-bytes count)
    (thunk)
    (advice-remove! mail/store:part-bytes count)
    reads))

(define (as-they-are next message part) (next message part))

(define (nothing next message part) #vu8())

(add! "named-often" 1 "S"
  (multipart "related" (page (apply string-append (map (lambda (i) "<img src='cid:one' alt=x>") (iota 3000))))
    (part "image/png" (png 10 10 50) "Content-ID: <one>" "Content-Disposition: inline; filename=one.png")))
(add! "empty-file" 1 "S"
  (multipart "related" (page "<img src='cid:none' alt=x>") (part "image/png" #vu8() "Content-ID: <none>" "Content-Disposition: inline; filename=none.png")))
(add! "many-files" 1 "S"
  (apply multipart "mixed" (part "text/plain" "see")
    (map (lambda (i) (part "image/png" (png 10 10 50) (format "Content-Disposition: attachment; filename=f~a.png" i))) (iota 60))))
(mail/store:index!)

(test "a picture that is refused is read once however often it is named, and one known to be empty not at all"
  (check-equal? 1 (reads-during nothing (lambda () (open! "named-often"))))
  (check-equal? '() (paths (mail-test/screens:shown)))
  (check-equal? '("one.png  50 B") (buttons))
  (check-equal? 0 (reads-during as-they-are (lambda () (open! "empty-file")))))

(test "a message has 50 pictures read, whether they can be drawn or not"
  (check-equal? 50 (reads-during nothing (lambda () (open! "many-files"))))
  (check-equal? 60 (length (buttons))))

(add! "limits" 1 "S"
  (apply multipart "related"
    (page (apply string-append (map (lambda (i) (format "<p>~a <img src='cid:p~a' alt='~a'></p>" i i (if (= i 0) "the large" ""))) (iota 53))))
    (part "image/png" (png 10 10 10000001) "Content-ID: <p0>" "Content-Disposition: inline; filename=p0.png")
    (part "image/png" (png 10 10 10000000) "Content-ID: <p1>" "Content-Disposition: inline; filename=p1.png")
    (map (lambda (i) (part "image/png" (png 10 10 100) (format "Content-ID: <p~a>" i) (format "Content-Disposition: inline; filename=p~a.png" i)))
         (map (lambda (i) (+ i 2)) (iota 51)))))

(for-each
  (lambda (i)
    (apply add! (format "heavy~a" i) (- 20 i) ""
      (multipart "mixed" (part "text/plain" "see") (part "image/png" (png 10 10 9000000) (format "Content-Disposition: inline; filename=heavy~a.png" i)))
      (if (= i 0) '() (list "References: <heavy0>"))))
  (iota 13))

(mail/store:index!)

(test "a picture over 10 MB and those after the 50th are their descriptions and sizes, and buttons"
  (let* ([b (open! "limits")] [shown (look b)])
    (check-equal? 50 (length (paths b)))
    (check-equal? '(("the large  10 MB" #f #f) ("p1.png" 10 10)) (list-head shown 2))
    (check-equal? '(("p50.png" 10 10) ("p51.png  100 B" #f #f) ("p52.png  100 B" #f #f)) (list-tail shown 50))
    (check-equal? '("p0.png  10 MB" "p51.png  100 B" "p52.png  100 B") (buttons))))

(test "a thread's pictures take 100 MB at most, the newest messages' first, and killing its buffer gives them back"
  (let ([kept '()])
    (define (note next bytes type name) (set! kept (cons (weak-cons bytes #f) kept)) (next bytes type name))
    (advice-add! web:publish! note)
    (let ([reads (reads-during as-they-are (lambda () (published-during (lambda () (open! "heavy0")))))])
      (advice-remove! web:publish! note)
      (check-equal? (map (lambda (i) (format "heavy~a.png" i)) (cddr (iota 13))) (map car (look (mail-test/screens:shown))))
      (check-equal? '(11 11) (list reads (length (still-served))))
      (let ([gone (car published)])
        (buffers:kill! (mail-test/screens:shown))
        (test-user:settle)
        (check-equal? '() (still-served))
        (check-equal? 404 (web-test/http:status (web-test/http:get gone)))
        (mail-test/memory:collect-all!)
        (check-equal? 11 (length kept))
        ;; The last picture read can still be held by the task that read it.
        (check (<= (length (filter (lambda (p) (not (bwp-object? (car p)))) kept)) 1))))))

(add! "points" 1 "S"
  (apply multipart "related"
    (page "<p><img src='cid:vast' alt='the vast'> <img src='cid:drawn' alt='the drawn'></p>"
          (apply string-append (map (lambda (i) (format "<p><img src='cid:n~a' alt='~a'></p>" i i)) (iota 7))))
    (part "image/png" (png 10000 5001 100) "Content-ID: <vast>" "Content-Disposition: inline; filename=vast.png")
    (part "image/svg+xml" "<svg xmlns='http://www.w3.org/2000/svg' width='7' height='5'/>" "Content-ID: <drawn>" "Content-Disposition: inline; filename=drawn.svg")
    (map (lambda (i) (part "image/png" (png 10000 5000 100) (format "Content-ID: <n~a>" i) (format "Content-Disposition: inline; filename=n~a.png" i))) (iota 7))))

(mail/store:index!)

(test "a picture of over 50 million points, one of a size unknown and those past a thread's 300 million are their descriptions and buttons"
  (let ([b (open! "points")])
    (check-equal? 6 (length (paths b)))
    (check-equal? '("vast.png  100 B" "drawn.svg  62 B" "n6.png  100 B") (buttons))))

(define (picture-message id flags . headers)
  (apply add! id 1 flags (multipart "mixed" (part "text/plain" (string-append "text of " id)) (part "image/png" (png 10 10 50) (format "Content-Disposition: inline; filename=~a.png" id)))
    headers))

(picture-message "fold1" "S")
(add! "fold2" 0 "S" (part "text/plain" "the newest") "References: <fold1>")
(mail/store:index!)

(test "a folded message's pictures are read once it opens, and stay when it is folded again"
  (check-equal? '() (published-during (lambda () (open! "fold2"))))
  (check-equal? '(folded open) (mail-test/screens:open-messages))
  (test-user:press! "C-u 9 p")
  (check-equal? 1
    (length (published-during
              (lambda () (mail-test/screens:press-until! "TAB" (lambda () (pair? (paths (mail-test/screens:shown)))))))))
  (check-equal? '(("fold1.png" 10 10)) (look (mail-test/screens:shown)))
  (check-equal? '() (published-during (lambda () (test-user:press! "TAB TAB") (mail/view:refresh! (mail-test/screens:shown)) (test-user:settle))))
  (check-equal? 1 (length (paths (mail-test/screens:shown)))))

(define (part-bytes-held run)
  (let ([held #f])
    (define (hold next message part) (unless held (suspend (lambda (resume) (set! held resume)))) (next message part))
    (advice-add! mail/store:part-bytes hold)
    (run (lambda () (test-runner:wait-until (lambda () held))) (lambda () (held void)))
    (advice-remove! mail/store:part-bytes hold)))

(add! "two" 1 "S"
  (multipart "mixed" (part "text/plain" "two pictures")
    (part "image/png" (png 10 10 50) "Content-Disposition: inline; filename=a.png") (part "image/png" (png 10 10 50) "Content-Disposition: inline; filename=b.png")))
(mail/store:index!)

(define (hold-second next message part)
  (when (equal? "b.png" (mail/store:part-file-name part)) (suspend (lambda (resume) (set! second resume))))
  (next message part))

(define second #f)

(test "C-g while a thread's pictures are read opens nothing and leaves nothing served"
  (layout:switch-to-buffer all)
  (mail/list:refresh! all)
  (test-user:settle)
  (mail-test/screens:goto! "two")
  (advice-add! mail/store:part-bytes hold-second)
  (published-during (lambda () (test-user:press! "RET") (test-runner:wait-until (lambda () second))))
  (check-equal? 1 (length (still-served)))
  (test-user:press! "C-g")
  (test-runner:wait-until (lambda () (null? (still-served))))
  (check-equal? #f (buffers:find "*mail: two*")))

(test "a thread killed while a refresh reads its pictures leaves nothing served"
  (advice-remove! mail/store:part-bytes hold-second)
  (add! "late1" 1 "S" (part "text/plain" "first"))
  (mail/store:index!)
  (let ([b (open! "late1")])
    (apply add! "late2" 0 "S" (multipart "mixed" (part "text/plain" "second") (part "image/png" (png 10 10 50) "Content-Disposition: inline; filename=a.png")
                                (part "image/png" (png 10 10 50) "Content-Disposition: inline; filename=b.png"))
      '("References: <late1>"))
    (set! second #f)
    (advice-add! mail/store:part-bytes hold-second)
    (published-during (lambda () (mail/store:index!) (test-runner:wait-until (lambda () second))))
    (check-equal? 1 (length (still-served)))
    (buffers:kill! b)
    (advice-remove! mail/store:part-bytes hold-second)
    (second void)
    (test-runner:wait-until (lambda () (fx= 2 (length published))))
    (test-runner:wait-until (lambda () (null? (still-served))))))

(test "a picture that cannot be read is its description, and the rest of its message opens"
  (define (fail next message part)
    (let ([program (mail/store:notmuch-program)])
      (dynamic-wind
        (lambda () (options:set! mail/store:notmuch-program "no-such-notmuch"))
        (lambda () (next message part))
        (lambda () (options:set! mail/store:notmuch-program program)))))
  (advice-add! mail/store:part-bytes fail)
  (let ([b (open! "places")])
    (buffers:kill! b)
    (let ([b (open! "places")])
      (advice-remove! mail/store:part-bytes fail)
      (check-equal? '("the first  100 B" "two.png  100 B" "one.png  100 B" "nothing here") (map car (look b)))
      (check-equal? '() (paths b))
      (check-equal? '("one.png  100 B" "two.png  100 B") (buttons))
      (buffers:kill! b))))

(for-each
  (lambda (i)
    (apply add! (format "crowd~a" i) (- 20 i) ""
      (apply multipart "mixed" (part "text/plain" (format "crowd text ~a" i))
        (map (lambda (n) (part "image/png" (png 10 10 50) (format "Content-Disposition: inline; filename=c~a-~a.png" i n))) (iota 45)))
      (if (= i 0) '() (list "References: <crowd0>"))))
  (iota 6))
(mail/store:index!)

(define (pictures-of n) (length (filter (lambda (name) (mail-test/maildir:contains? name (format "c~a-" n))) (map car (look (mail-test/screens:shown))))))

(define (lines-with text) (filter (lambda (line) (mail-test/maildir:contains? line text)) (mail-test/screens:lines)))

(test "opening a thread reads 200 pictures, the newest messages' first, and its refreshes no more; the rest are offered"
  (check-equal? 200
    (reads-during as-they-are
      (lambda ()
        (open! "crowd0")
        (mail-test/screens:wait-until (lambda () (not (member "unread" (mail-test/maildir:message-tags "crowd0")))))
        (mail/view:refresh! (mail-test/screens:shown)))))
  (check-equal? '(0 20 45 45 45 45) (map pictures-of (iota 6)))
  (check-equal? '("45 pictures sent in this message not loaded. Load" "25 pictures sent in this message not loaded. Load") (lines-with "not loaded"))
  (check-equal? 270 (length (buttons-in (mail-test/screens:shown)))))

(test "a message past the 200 reads its own pictures at Load, and when it is folded and opened again"
  (mail-test/screens:goto! "45 pictures sent")
  (check-equal? 45
    (reads-during as-they-are (lambda () (mail-test/screens:press-until! "RET" (lambda () (fx= 45 (pictures-of 0)))))))
  (mail-test/screens:goto! "crowd text 1")
  (check-equal? 25
    (reads-during as-they-are (lambda () (mail-test/screens:press-until! "p TAB TAB" (lambda () (fx= 45 (pictures-of 1)))))))
  (check-equal? '() (lines-with "not loaded")))

;;; The network

(define elsewhere
  (list "ftp://a.example/x.png" "data:image/png;base64,AAAA" "//a.example/x.png" "/published/x" "x.png" "javascript:x()" "file:///etc/x.png" "blob:https://a.example/x"
    "tuna:x" "https://" "about:blank"))

(add! "network" 2 "S"
  (page "<p>Sale <img src=' https://a.example/banner.png ' width=600 height=120 alt=Banner><img src='HTTP://B&#252;cher.example/lamp.png'></p>"
    "<p><img src='https://a.example/open.gif' width='1' height='1'><img src='https://a.example/open2.gif' width=' 0 '><img src='https://a.example/open3.gif' width=90 style='width:1px'></p>"
    "<div style='display:none'><img src='https://a.example/hidden.gif'></div><p><img srcset='https://a.example/set.png 2x' alt=set></p>"
    (apply string-append (map (lambda (address) (format "<img src='~a' alt='elsewhere'>" address)) elsewhere))))
(add! "network2" 1 "S" (page "<p>More <img src='https://a.example/more.png' alt=more></p>") "References: <network>")
(mail/store:index!)

(define (offers) (filter (lambda (line) (mail-test/maildir:contains? line "on the network")) (mail-test/screens:lines)))

(test "pictures on the network are counted on a first line and their addresses stand nowhere in the page"
  (open! "network")
  (test-user:press! "S-TAB")
  (check-equal? '("2 pictures on the network not loaded. Load" "1 picture on the network not loaded. Load") (offers))
  (check-equal? '() (paths (mail-test/screens:shown)))
  (check-equal? "2 pictures on the network not loaded. Load" (list-ref (mail-test/screens:lines) 3))
  (check-equal? #f (mail-test/maildir:contains? (format "~s" (test-user:screen)) "a.example")))

(test "i loads those of the message at point, http and https alone and none of 0 or 1 pixel, through refreshes and until the thread closes"
  (mail-test/screens:goto! "Sale")
  (mail-test/screens:press-until! "i" (lambda () (pair? (paths (mail-test/screens:shown)))))
  (check-equal? '("https://a.example/banner.png" "http://xn--bcher-kva.example/lamp.png") (paths (mail-test/screens:shown)))
  (check-equal? '("1 picture on the network not loaded. Load") (offers))
  (check-equal? 12 (length (filter (lambda (l) (member (car l) '("elsewhere" "set"))) (look (mail-test/screens:shown)))))
  (check (mail-test/maildir:contains? (mail-test/screens:line-at-point) "Sale"))
  (mail-test/screens:press-until-said! "i" "No pictures to load")
  (mail/view:refresh! (mail-test/screens:shown))
  (check-equal? 2 (length (paths (mail-test/screens:shown))))
  (buffers:kill! (mail-test/screens:shown))
  (open! "network")
  (check-equal? '() (paths (mail-test/screens:shown))))

(test "RET and a click on the line load too"
  (mail-test/screens:goto! "1 picture on")
  (mail-test/screens:press-until! "RET" (lambda () (equal? '("https://a.example/more.png") (paths (mail-test/screens:shown)))))
  (test-user:press! "C-u 9 p")
  (test-user:click! (mail-test/screens:view) (mail-test/screens:position-of (mail-test/screens:shown) "Load"))
  (mail-test/screens:wait-until (lambda () (equal? 3 (length (paths (mail-test/screens:shown)))))))

(test "pictures that cannot be loaded for a reason of notmuch's stay offered, and it is said"
  (buffers:kill! (mail-test/screens:shown))
  (open! "network")
  (mail-test/screens:goto! "More")
  (options:set! mail/store:notmuch-program "no-such-notmuch")
  (check (mail-test/maildir:contains? (mail-test/screens:refused-by "i") "could not start no-such-notmuch"))
  (options:unset! mail/store:notmuch-program)
  (check-equal? '() (paths (mail-test/screens:shown)))
  (mail-test/screens:press-until! "i" (lambda () (pair? (paths (mail-test/screens:shown))))))

(test "mail/view:load-pictures? loads them always"
  (buffers:kill! (mail-test/screens:shown))
  (options:set! mail/view:load-pictures? #t)
  (open! "network")
  (options:unset! mail/view:load-pictures?)
  (check-equal? 3 (length (paths (mail-test/screens:shown))))
  (check-equal? '() (offers)))

;;; The browser

(define latin (mail-test/pictures:bytes "<p>caf" #vu8(#xe9) "</p><img src='https://a.example/x.png'>"))

(add! "opened" 1 "S"
  (multipart "mixed" (part "text/html; charset=iso-8859-1" latin)
    (part "application/pdf" "%PDF" "Content-Disposition: attachment; filename=a.pdf")
    (part "text/html" "<p>an attached page</p>" "Content-Disposition: attachment; filename=b.html")
    (part "bad type/x;y" "odd" "Content-Disposition: attachment; filename=c.bin")))
(add! "forwards" 1 "S" (multipart "mixed" (enclosed (page "<p>inner page</p>")) (page "<p>outer page</p>")))
(add! "forwards-words" 1 "S" (multipart "mixed" (page "<p>outer page</p>") (enclosed (part "text/plain" "inner words"))))
(add! "plain-around" 1 "S" (multipart "mixed" (part "text/plain" "outer words") (enclosed (page "<p>inner page</p>"))))
(add! "no-page" 1 "S" (part "text/plain" "words"))
(mail/store:index!)

(define (opened)
  (let ([calls (filter (lambda (call) (equal? "tunaOpenPublished" (car call))) (test-user:take-page-calls!))])
    (map (lambda (call) (cdr (assoc "path" (cdr call)))) calls)))

(define (press-v!)
  (opened)
  (test-user:press! "v")
  (let ([paths '()])
    (mail-test/screens:wait-until (lambda () (set! paths (append paths (opened))) (pair? paths)))
    (car paths)))

(define (answer path)
  (let ([r (web-test/http:get path)])
    (list (web-test/http:header r "content-type") (web-test/http:header r "content-disposition"))))

(test "v on an attachment's button opens it in a tab, and again the same file"
  (open! "opened")
  (goto-button! "a.pdf")
  (let ([path (press-v!)])
    (check-equal? '("application/pdf" "inline; filename*=UTF-8''a.pdf") (answer path))
    (check-equal? path (press-v!))
    (goto-button! "b.html")
    (check-equal? '("text/html" "attachment; filename*=UTF-8''b.html") (answer (press-v!)))
    (goto-button! "c.bin")
    (check-equal? "attachment; filename*=UTF-8''c.bin" (cadr (answer (press-v!))))
    (check (web:published? path))
    (mail/view:refresh! (mail-test/screens:shown))
    (check (web:published? path))
    (buffers:kill! (mail-test/screens:shown))
    (check-equal? #f (web:published? path))))

(define (point-at-picture! n after)
  (views:set-point! (mail-test/screens:view) (+ after (document:node-start (list-ref (images (mail-test/screens:shown)) n)))))

(test "v before or after a picture in the text or above the buttons opens it, as the type its bytes tell"
  (open! "places")
  (for-each
    (lambda (n after name)
      (point-at-picture! n after)
      (check-equal? (list "image/png" (string-append "inline; filename*=UTF-8''" name)) (answer (press-v!))))
    '(0 0 1 1) '(0 1 0 1) '("one.png" "one.png" "two.png" "two.png"))
  (point-at-picture! 3 0)
  (check-equal? "text/html" (car (answer (press-v!))))
  (open! "attached")
  (point-at-picture! 0 0)
  (check-equal? "inline; filename*=UTF-8''sunday.jpg" (cadr (answer (press-v!)))))

(test "v elsewhere downloads the page of the message point is in, one inside another too, in letters any browser reads, and says what opening it tells"
  (open! "opened")
  (mail-test/screens:goto! "caf")
  (echo-area:message! "")
  (let ([path (press-v!)])
    (check-equal? '("text/html" "attachment; filename*=UTF-8''message.html") (answer path))
    (check-equal? "\xFEFF;<p>café</p><img src='https://a.example/x.png'>"
      (let ([text (web-test/http:body (web-test/http:get path))]) (if (char=? #\xFEFF (string-ref text 0)) text (string-append "\xFEFF;" text)))))
  (mail-test/screens:wait-until (lambda () (equal? "Opened there, its pictures tell the sender you read it" (echo-area:current-message))))
  (open! "forwards")
  (mail-test/screens:goto! "inner page")
  (check-equal? #t (mail-test/maildir:contains? (web-test/http:body (web-test/http:get (press-v!))) "inner page"))
  (mail-test/screens:goto! "outer page")
  (check-equal? #t (mail-test/maildir:contains? (web-test/http:body (web-test/http:get (press-v!))) "outer page"))
  (open! "forwards-words")
  (mail-test/screens:goto! "inner words")
  (check-equal? #t (mail-test/maildir:contains? (web-test/http:body (web-test/http:get (press-v!))) "outer page"))
  (open! "plain-around")
  (mail-test/screens:goto! "outer words")
  (check-equal? #t (mail-test/maildir:contains? (web-test/http:body (web-test/http:get (press-v!))) "inner page"))
  (open! "no-page")
  (mail-test/screens:press-until-said! "v" "This message has no HTML"))

(test "an attachment over 100 MB is not opened, and the files opened before go once all are over 100 MB"
  (define size 100000001)
  (define (sized next part) size)
  (define (large next message part) (make-bytevector size 0))
  (open! "opened")
  (goto-button! "a.pdf")
  (advice-add! mail/store:part-size sized)
  (check-equal? "a.pdf is 100 MB, and Tuna opens up to 100 MB" (mail-test/screens:refused-by "v"))
  (advice-remove! mail/store:part-size sized)
  (set! size 60000000)
  (advice-add! mail/store:part-bytes large)
  (let ([first (press-v!)])
    (goto-button! "b.html")
    (let ([second (press-v!)])
      (advice-remove! mail/store:part-bytes large)
      (check-equal? '(#f #t) (map web:published? (list first second)))
      (buffers:kill! (mail-test/screens:shown))
      (check-equal? #f (web:published? second)))))

(test "a thread closed while its attachment is read opens nothing"
  (open! "opened")
  (goto-button! "a.pdf")
  (part-bytes-held
    (lambda (wait release!)
      (opened)
      (published-during
        (lambda ()
          (eval-test/caught-reports:during
            (lambda ()
              (test-user:press! "v")
              (wait)
              (buffers:kill! (mail-test/screens:shown))
              (release!)
              (mail-test/screens:wait-until (lambda () (equal? "This message is no longer here" (echo-area:current-message))))))))))
  (check-equal? '() published)
  (check-equal? '() (opened)))
