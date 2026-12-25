#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (views) (layout) (options) (web) (ask) (echo-area)
        (mail) (mail store) (mail sync) (mail list) (mail view) (mail-test maildir) (mail-test pictures) (mail-test screens))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(options:set! mail/sync:command #f)

(define now (time-second (current-time)))

(define (add! id hours body)
  (mail-test/maildir:add-message! "purelymail/Lists"
    (mail-test/pictures:bytes "From: Ann <ann@example.net>\nTo: jay@example.org\nSubject: " id "\nMessage-ID: <" id ">\nDate: "
      (mail-test/screens:date-at (- now (* 3600 hours))) "\nMIME-Version: 1.0\n" body)
    "S"))

(define part mail-test/pictures:part)
(define multipart mail-test/pictures:multipart)
(define (page . html) (part "text/html; charset=utf-8" (apply string-append "<!doctype html>" html)))
(define (repeat n s) (apply string-append (map (lambda (i) s) (iota n))))

(add! "sale" 1
  (multipart "alternative" (part "text/plain" "the plain text")
    (page "<style>.gone,.far{display:none} @media (max-width:480px){.near{display:none} .far{display:block}}</style>"
      "<table bgcolor=red><tr><td>The sale<td>starts now</table><p class=gone>hidden</p><p class=near>on a desk</p><p class=far>on a phone</p>"
      "<p><a href='https://shop.example/'>Shop <span class=gone>www.other.example</span></a></p>"
      "<p><a href='https://login.attacker.test/'>www.your<span class=gone>-</span>bank.example</a>")))
(add! "page-alone" 2 (page "<p>only a page</p>"))
(add! "words-alone" 3 (part "text/plain" "only words"))
(add! "too-many" 4 (page (repeat 3100 "<b>w</b> ") "<p>the end</p>"))
(add! "too-long" 5 (multipart "alternative" (part "text/plain" "short words") (page (make-string 500001 #\a))))
(add! "too-deep" 6 (multipart "alternative" (part "text/plain" "deep words") (page (repeat 600 "<div>") "in")))
(define costly (page "<style>z~p~p~p~p~p~p{top:0}</style>" (repeat 60 "<p>") "x"))
(add! "many-parts" 8 (apply multipart "mixed" (page "<p>first <b>page</b></p>") (map (lambda (i) (if (= i 1499) (page "<p>last page</p>") costly)) (iota 1500))))
(add! "photos" 7
  (multipart "related"
    (page "<style>.b{background:url(cid:two)}</style><p>see <img src='cid:one' alt='the first'><img src='cid:one' width=1 height=9><img src='cid:nobody' alt=none></p><p class=b>on it</p>"
      "<p><img src='http://127.0.0.1:1/x.png' alt=far><img src='http://127.0.0.1:1/y.png' width=1></p><p style='background:url(http://127.0.0.1:1/z.png)'>below")
    (part "image/png" (mail-test/pictures:png-start 60 40 100) "Content-ID: <one>" "Content-Disposition: inline; filename=one.png")
    (part "image/png" (mail-test/pictures:png-start 30 30 100) "Content-ID: <two>" "Content-Disposition: inline; filename=two.png")
    (part "image/png" (mail-test/pictures:png-start 40000 40000 100) "Content-ID: <three>" "Content-Disposition: inline; filename=three.png")))
(mail/store:index!)

(define all (mail/list:show! "lists" "folder:purelymail/Lists" #f))

(define (open! id)
  (mail/view:show! (car (mail/store:search (format "id:~a" id) 1 #f)) all (lambda (b) (layout:switch-to-buffer b) (mail-test/screens:view)))
  (test-user:settle))

(define (text) (mail-test/screens:text-of (mail-test/screens:shown)))
(define (shows? part) (mail-test/maildir:contains? (text) part))

(define (count-of s part)
  (let loop ([i 0] [n 0])
    (cond [(> (+ i (string-length part)) (string-length s)) n] [(string=? part (substring s i (+ i (string-length part)))) (loop (+ i 1) (+ n 1))] [else (loop (+ i 1) n)])))

(define (nodes)
  (let ([found '()])
    (let walk ([node (document:token (buffers:document (mail-test/screens:shown)) 0)])
      (set! found (cons node found))
      (unless (document:atom? node)
        (document:for-each-child node (+ (document:node-start node) 1) (- (document:node-end node) 1)
          (lambda (child at) (when (document:node? child) (walk child))))))
    (reverse found)))

(define (of-kind kind) (filter (lambda (node) (eq? kind (document:node-kind node))) (nodes)))
(define (attribute node name) (document:node-attribute node name #f))
(define (design) (let ([pages (of-kind 'mail/original:page)]) (and (pair? pages) (car pages))))

(define (press-h! shown?) (mail-test/screens:press-until! "h" shown?))

(test "h shows a message as formatted text, as its sender designed it and as plain text, and then the first again; the first is formatted text"
  (open! "sale")
  (check-equal? '(#f #t) (list (and (design) #t) (shows? "on a desk")))
  (press-h! design)
  (check (shows? "The sale\nstarts now\non a desk\nShop\nwww.yourbank.example\n"))
  (check-equal? 1 (length (mail-test/screens:elements "mail-original")))
  (press-h! (lambda () (shows? "the plain text")))
  (check-equal? #f (design))
  (press-h! (lambda () (shows? "starts now")))
  (check-equal? #f (design)))

(test "a message of a page alone has two forms, and one of plain words one"
  (open! "page-alone")
  (mail-test/screens:goto! "only a page")
  (press-h! design)
  (press-h! (lambda () (not (design))))
  (open! "words-alone")
  (mail-test/screens:press-until-said! "h" "This message has one form only"))

(options:set! mail/view:form 'original)

(test "with original for mail/view:form a thread opens so, and its links are those its design shows"
  (buffers:kill! (buffers:find "*mail: sale*"))
  (open! "sale")
  (check (design))
  (check-equal? '("Shop" "www.yourbank.example") (map mail/view:link-text (mail/view:links (mail-test/screens:view))))
  (check-equal? '("https://shop.example/" "https://login.attacker.test/") (map (lambda (n) (attribute n 'href)) (mail/view:links (mail-test/screens:view)))))

(define (asked-at text)
  (let ([question #f])
    (mail-test/screens:goto! text)
    (options:set! ask:y-or-n-reader (lambda (q) (set! question q) #f))
    (test-user:press! "RET")
    (test-user:settle)
    (options:unset! ask:y-or-n-reader)
    question))

(test "RET on a link follows it, and asks first where what the design shows of it is another site, whatever it hides"
  (test-user:take-page-calls!)
  (check-equal? "The link says www.yourbank.example but goes to login.attacker.test. Open login.attacker.test? " (asked-at "yourbank"))
  (check-equal? '() (test-user:take-page-calls!))
  (check-equal? #f (asked-at "Shop"))
  (check-equal? 1 (length (filter (lambda (call) (equal? "tunaOpen" (car call))) (test-user:take-page-calls!)))))

(define (width-told! width) (web:post-report! (test-user:client) (list '("type" . "mail-width") (cons "name" (attribute (design) 'name)) (cons "width" width))))

(test "a width past which the sender shows other text reads the message again, and one that is not leaves it"
  (check-equal? '(#t #f) (map shows? '("on a desk" "on a phone")))
  (width-told! 390)
  (mail-test/screens:wait-until (lambda () (shows? "on a phone")))
  (check-equal? #f (shows? "on a desk"))
  (let ([before (attribute (design) 'name)])
    (width-told! 470.5)
    (test-user:settle)
    (check-equal? before (attribute (design) 'name)))
  (width-told! 700)
  (mail-test/screens:wait-until (lambda () (shows? "on a desk"))))

(test "a report that names no page shown, or no width, changes nothing"
  (let ([before (attribute (design) 'name)])
    (for-each (lambda (item) (web:post-report! (test-user:client) (cons '("type" . "mail-width") item)))
      (list '(("name" . "mail0") ("width" . 300)) (list (cons "name" before)) (list (cons "name" before) '("width" . "9")) (list (cons "name" before) '("width" . -1)) '()))
    (test-user:settle)
    (check-equal? before (attribute (design) 'name))))

(test "a design past a limit is shown as formatted text, under a line that says why, and one neither form can show as its plain text, under one line"
  (open! "too-many")
  (check-equal? #f (design))
  (check (shows? "The sender's design is in too many pieces to show, so this is its formatted text\nw w w"))
  (check (shows? "the end"))
  (open! "too-long")
  (check-equal? #f (shows? "design"))
  (check (shows? "The HTML is 500 kB, too large to show. Save it\nshort words"))
  (open! "too-deep")
  (check-equal? #f (shows? "design"))
  (check (shows? "The HTML is 3 kB, nested too deeply to show. Save it\ndeep words")))

(define (sources) (map (lambda (n) (attribute n 'src)) (of-kind 'mail/original:image)))

(test "a message of any number of costly pages opens at once: past a limit its other pages are formatted text, under one line that says so"
  (options:set! mail/view:form 'original)
  (let ([start (current-time 'time-thread)])
    (open! "many-parts")
    (check (< (time-second (time-difference (current-time 'time-thread) start)) 5)))
  (check-equal? '(#t #t 1) (list (shows? "first page") (shows? "last page") (count-of (text) "The sender's design is"))))

(test "a picture sent in the message shows in its place and behind its text, those of the network wait for Load, and one too large to draw never shows"
  (open! "photos")
  (check (shows? "2 pictures on the network not loaded. Load\n"))
  (check-equal? '(#t #f #f) (map (lambda (src) (and src (web:published? src))) (sources)))
  (check-equal? 2 (length (of-kind 'mail/original:spacer)))
  (check (mail-test/maildir:contains? (apply string-append (attribute (design) 'styles)) "background:url(\"/"))
  (check-equal? '("three.png  100 B") (map test-user:element-text (mail-test/screens:elements "ui-button")))
  (views:set-point! (mail-test/screens:view) (document:node-start (car (of-kind 'mail/original:image))))
  (check-equal? "one.png" (mail/store:part-file-name (mail/view:file-at (mail-test/screens:view))))
  (mail-test/screens:press-until! "i" (lambda () (not (shows? "Load"))))
  (check-equal? '(#t #f "http://127.0.0.1:1/x.png") (map (lambda (src) (if (and src (web:published? src)) #t src)) (sources)))
  (check-equal? #f (mail-test/maildir:contains? (apply string-append (attribute (design) 'styles)) "127.0.0.1")))

(test "a thread that closes gives back the pictures its design showed"
  (let ([path (car (sources))])
    (check (web:published? path))
    (mail-test/screens:press-until! "q" (lambda () (not (equal? "*mail: photos*" (mail-test/screens:shown-name)))))
    (check-equal? #f (web:published? path))))
