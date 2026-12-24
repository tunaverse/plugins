#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (design-tokens) (options) (web) (views) (layout) (mail) (mail store) (mail sync) (mail list) (mail view)
        (mail-test maildir) (mail-test corpus) (mail-test marked) (mail-test pictures) (mail-test screens) (views-test settled))

(mail-test/maildir:require-programs! '("notmuch" "python3"))
(mail-test/corpus:make!)
(options:set! mail/sync:command #f)
(mail-test/pictures:start!)

(define now (time-second (current-time)))

(define (add! id body)
  (mail-test/maildir:add-message! "work/Lists"
    (mail-test/pictures:bytes "From: Ann <ann@example.net>\nTo: robin@work.example\nSubject: " id "\nMessage-ID: <" id ">\nDate: "
      (mail-test/screens:date-at (- now 3600)) "\nMIME-Version: 1.0\n" body)
    "S"))

(define part mail-test/pictures:part)
(define multipart mail-test/pictures:multipart)

(define (page-part . html) (part "text/html; charset=utf-8" (apply string-append html)))

(define (at path) (mail-test/pictures:address path))

(define (lines n) (apply string-append (map (lambda (i) (format "<p>line ~a</p>" i)) (iota n))))

;; What ImageMagick wrote of 7 pixels by 5, with Exif data that turn it.
(define turned-jpeg
  "ffd8ffe1002e45786966000049492a000800000002000f010300010000000000000012010300010000000600000000000000ffe000104a46494600010100000000000000ffdb004300030202020202030202020303030304060404040404080606050609080a0a090809090a0c0f0c0a0b0e0b09090d110d0e0f101011100a0c12131210130f101010ffdb00430103030304030408040408100b090b1010101010101010101010101010101010101010101010101010101010101010101010101010101010101010101010101010ffc00011080005000703011100021101031101ffc40014000100000000000000000000000000000008ffc40014100100000000000000000000000000000000ffc4001501010100000000000000000000000000000709ffc40014110100000000000000000000000000000000ffda000c03010002110311003f003a03154dffd9")

;; Of 7 pixels by 5, from ImageMagick.
(define red-png
  "89504e470d0a1a0a0000000d4948445200000007000000050103000000b354649b000000206348524d00007a26000080840000fa00000080e8000075300000ea6000003a98000017709cba513c00000006504c5445ff0000ffffff411d341100000001624b474401ff022dde0000000774494d4507ea0c161735392fd4884d0000000b4944415408d76360800100000a0001e7f8dafa0000000049454e44ae426082")

(define (from-hex hex)
  (u8-list->bytevector (map (lambda (i) (string->number (substring hex (* 2 i) (* 2 (+ i 1))) 16)) (iota (quotient (string-length hex) 2)))))

(add! "every-way"
  (page-part
    "<style>body{background:url(" (at "/style.png") ")} @import '" (at "/import.css") "'; @font-face{font-family:a;src:url(" (at "/font.woff") ")} p::before{content:url(" (at "/before.png") ")}</style>"
    "<link rel=stylesheet href='" (at "/link.css") "'><link rel=icon href='" (at "/icon.png") "'><link rel=preload as=image href='" (at "/preload.png") "'>"
    "<meta http-equiv=refresh content='0;url=" (at "/refresh") "'><base href='" (at "/base/") "'>"
    "<body background='" (at "/body.png") "'><table background='" (at "/table.png") "'><tr><td background='" (at "/cell.png") "'>The sale</table>"
    "<p style=\"background-image:url('" (at "/inline.png") "'); list-style-image:url(" (at "/list.png") ")\">starts now</p>"
    "<img src='" (at "/shown-90x30.png") "' srcset='" (at "/set.png") " 2x' alt='the banner' width=90 height=30>"
    "<img srcset='" (at "/only-set.png") " 1x' alt='a set'><picture><source srcset='" (at "/source.png") "'><img alt='a picture' src='" (at "/in-picture-40x40.png") "'></picture>"
    "<img src='" (at "/pixel-1x1.png") "' width=1 height=1><img src='cid:nobody' alt=nobody><img src='//127.0.0.1/no-scheme.png' alt=x><img src='base-relative.png' alt=x>"
    "<img src='ftp" (substring (at "/ftp.png") 4 (string-length (at "/ftp.png"))) "' alt=x><img src='javascript:fetch(`" (at "/script") "`)' alt=x>"
    "<img src='data:image/svg+xml,<svg xmlns=\"http://www.w3.org/2000/svg\"><image href=\"" (at "/in-data.png") "\"/></svg>' alt=x>"
    "<img longdesc='" (at "/longdesc") "' lowsrc='" (at "/lowsrc.png") "' dynsrc='" (at "/dynsrc") "' data-src='" (at "/data-src.png") "' alt=x>"
    "<input type=image src='" (at "/input.png") "'><video poster='" (at "/poster.png") "' src='" (at "/video") "'></video><audio src='" (at "/audio") "'></audio>"
    "<object data='" (at "/object") "'></object><embed src='" (at "/embed") "'><iframe src='" (at "/iframe") "'></iframe><script src='" (at "/script.js") "'></script>"
    "<svg><image href='" (at "/svg.png") "'/><use href='" (at "/use.svg#a") "'/></svg><a href='https://a.example/' ping='" (at "/ping") "'>a link</a>"))
(add! "from-the-network"
  (page-part "<p>top</p><img src='" (at "/held/sized-300x200.png") "' width=300 height=200 alt=sized><p>after the sized one</p>"
    (lines 40) "<img src='" (at "/held/unsized-300x201.png") "' alt=unsized><p>after the unsized one</p>" (lines 60)))
(add! "stretched"
  (page-part "<img src='" (at "/held/spacer-1x1.png") "' width=600 height=20 alt=spacer><p>after the spacer</p><img src='" (at "/held/flat-300x200.png")
    "' width=600 height=100 alt=flat><p>after the flat one</p>"))
(add! "stretched-sent"
  (multipart "related" (page-part "<img src='cid:red' width=600 height=20 alt=red><p>after the red one</p>")
    (part "image/png" (from-hex red-png) "Content-ID: <red>")))
(add! "sent"
  (multipart "related" (page-part "<p>turned <img src='cid:turned' alt='turned'></p><p>broken <img src='cid:broken' alt='the broken one' width=200 height=50></p>")
    (part "image/jpeg" (from-hex turned-jpeg) "Content-ID: <turned>")
    (part "image/png" (mail-test/pictures:png-start 200 50 90) "Content-ID: <broken>")))
(add! "side-by-side"
  (multipart "related" (page-part "<p>two <img src='cid:p0' width=70 height=50><img src='cid:p1' width=70 height=50></p>")
    (part "image/png" (from-hex red-png) "Content-ID: <p0>" "Content-Disposition: inline; filename=p0.png")
    (part "image/png" (from-hex red-png) "Content-ID: <p1>" "Content-Disposition: inline; filename=p1.png")))
(mail-test/maildir:notmuch "new")

(define page (test-browser:open (page-options [width 1000] [height 600] [color-scheme (color-scheme light)])))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define (settle!) (views-test/settled:settle! page (views:id (layout:selected-view))))

(define all (mail/list:show! "everything" "*" #t))

(define (open! id)
  (mail/view:show! (car (mail/store:search (format "id:~a" id) 1 #t)) all (lambda (b) (layout:switch-to-buffer b) (mail-test/screens:view)))
  (settle!))

;; Whatever the page asked for before this is in the log once this is.
(define (requests-so-far)
  (let ([mark (format "/mark~a" (length (mail-test/pictures:requests)))])
    (evaluate (format "fetch(~s, { mode: 'no-cors' }).then(() => true)" (at mark)))
    (test-runner:wait-until (lambda () (member mark (mail-test/pictures:paths))))
    (remp (lambda (path) (mail-test/maildir:contains? path "/mark")) (mail-test/pictures:paths))))

(define loaded "[...document.querySelectorAll('.mail-message-body img')].every((i) => i.complete)")

(define (wait-loaded!) (test-runner:wait-until (lambda () (evaluate loaded))) (settle!))

(test "until Load nothing a message names is asked for, in whatever way it names it, and then its pictures alone, by requests that do not name Tuna"
  (open! "every-way")
  (check (mail-test/maildir:contains? (mail-test/screens:text-of (mail-test/screens:shown)) "2 pictures on the network not loaded. Load"))
  (check-equal? '() (requests-so-far))
  (test-browser:click! page (car (test-browser:call (lambda () (page-query page ".mail-message-verb")))))
  (test-runner:wait-until (lambda () (evaluate "document.querySelectorAll('.mail-message-body img').length === 2")))
  (wait-loaded!)
  (check-equal? '("/in-picture-40x40.png" "/shown-90x30.png") (list-sort string<? (requests-so-far)))
  (let ([tuna (let ([url (web:url)]) (substring url 7 (- (string-length url) 1)))])
    (check (mail-test/maildir:contains? (web:url) tuna))
    (for-each
      (lambda (line)
        (unless (mail-test/maildir:contains? line "/mark")
          (check-equal? '(#f #f #f #f)
            (map (lambda (part) (mail-test/maildir:contains? line part)) (list tuna "referer=" "origin=" "cookie=")))))
      (mail-test/pictures:requests)))
  (check-equal? '#(90 40) (evaluate "[...document.querySelectorAll('.mail-message-body img')].map((i) => i.getBoundingClientRect().width)")))

(define (top-of text)
  (evaluate (format "[...document.querySelectorAll('.mail-message-body .line')].find((l) => l.textContent.startsWith(~s)).getBoundingClientRect().top" text)))

(define (first-line)
  (evaluate
    (string-append "(() => { const top = document.querySelector('.layout-view.selected .view').getBoundingClientRect().top;"
      " const line = [...document.querySelectorAll('.mail-message-body .line')].find((l) => l.textContent.startsWith('line') && l.getBoundingClientRect().top >= top);"
      " return line.textContent + line.getBoundingClientRect().top; })()")))

(test "a picture that arrives moves nothing where the message told its size, and nothing that is read where it did not"
  (open! "from-the-network")
  (test-browser:press! page "i")
  (test-runner:wait-until (lambda () (member "/held/sized-300x200.png" (mail-test/pictures:paths))))
  (settle!)
  (let ([before (top-of "after the sized one")])
    (mail-test/pictures:release-held!)
    (wait-loaded!)
    (check-equal? before (top-of "after the sized one"))
    (check-equal? 200 (evaluate "document.querySelector('.mail-message-body img').getBoundingClientRect().height")))
  (views:set-point! (layout:selected-view) (mail-test/screens:position-of (mail-test/screens:shown) "after the unsized one"))
  (settle!)
  (test-browser:press! page "C-u 0 C-l")
  (settle!)
  (test-browser:press! page "C-n C-n C-n C-u 0 C-l")
  (test-runner:wait-until (lambda () (member "/held/unsized-300x201.png" (mail-test/pictures:paths))))
  (settle!)
  (let ([before (first-line)])
    (check (evaluate "document.querySelector('.mail-message-body img[alt=unsized]').getBoundingClientRect().height < 100"))
    (mail-test/pictures:release-held!)
    (test-runner:wait-until (lambda () (evaluate "document.querySelector('.mail-message-body img[alt=unsized]').getBoundingClientRect().height === 201")))
    (settle!)
    (check-equal? before (first-line))))

(define (picture-sizes)
  (evaluate "[...document.querySelectorAll('.mail-message-body img')].map((i) => { const r = i.getBoundingClientRect(); return [Math.round(r.width), Math.round(r.height)]; })"))

(test "a picture has the two sides its page gives, whatever its own proportions, before it arrives and after"
  (open! "stretched")
  (test-browser:press! page "i")
  (test-runner:wait-until (lambda () (for-all (lambda (path) (member path (mail-test/pictures:paths))) '("/held/spacer-1x1.png" "/held/flat-300x200.png"))))
  (settle!)
  (let ([before (cons* (picture-sizes) (map top-of '("after the spacer" "after the flat one")))])
    (check-equal? '#(#(600 20) #(600 100)) (car before))
    (mail-test/pictures:release-held!)
    (wait-loaded!)
    (check-equal? before (cons* (picture-sizes) (map top-of '("after the spacer" "after the flat one")))))
  (open! "stretched-sent")
  (wait-loaded!)
  (check-equal? '#(#(600 20)) (picture-sizes)))

(test "a picture sent in the message has the room its bytes tell, one its camera turned too, and a broken one shows its description"
  (open! "sent")
  (wait-loaded!)
  (check-equal? '#(5 7 5 7)
    (evaluate "(() => { const i = document.querySelector('.mail-message-body img'); return [i.width, i.height, i.naturalWidth, i.naturalHeight]; })()"))
  (check-equal? '#("the broken one" 0 #t)
    (evaluate "(() => { const i = document.querySelectorAll('.mail-message-body img')[1]; return [i.alt, i.naturalWidth, i.width > 50]; })()"))
  (open! "inline-1@corpus.example")
  (wait-loaded!)
  (check-equal? '#(#(400 160 400 160) #(400 160 400 160))
    (evaluate "[...document.querySelectorAll('.mail-message-body img')].map((i) => [i.width, i.height, i.naturalWidth, i.naturalHeight])")))

(test "a refresh leaves each picture the element it is"
  (evaluate "document.querySelectorAll('.mail-message-body img').forEach((i) => { i.mine = true; })")
  (mail/store:tag! '("inline-1@corpus.example") '("+flagged"))
  (mail/view:refresh! (mail-test/screens:shown))
  (settle!)
  (check-equal? '#(#t #t) (evaluate "[...document.querySelectorAll('.mail-message-body img')].map((i) => i.mine === true && i.complete)")))

(define (places) (evaluate "[...document.querySelectorAll('.mail-message-body img, .mail-message-body .line')].map((e) => { const r = e.getBoundingClientRect(); return [r.left, r.top, r.width, r.height].map(Math.round).join(' '); })"))

(define (settled-places) (settle!) (places))

(define (page-height! n)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride"
        (list (cons "width" 1000) (cons "height" n) (cons "deviceScaleFactor" 1) (cons "mobile" #f))))))

(test "a jump, M-s l, a search and the region leave the pictures and the text around them where they stand"
  ;; Tall enough that the matching line stays in the window over M-s l's
  ;; prompt.
  (page-height! 620)
  (let ([before (settled-places)])
    (check-equal? (cons before 1)
      (mail-test/marked:during-jump! page "f i x" "fix" 1 (lambda () (cons (places) (evaluate "document.querySelectorAll('.mail-message-body [data-flash-label]').length")))))
    (settle!)
    (check-equal? before (mail-test/marked:during-line-picker! page "f i x" places))
    (settle!)
    (test-browser:press! page "C-s a f t e r")
    (check-equal? before (settled-places))
    (test-browser:press! page "C-g C-g")
    (settle!)
    (test-browser:press! page "M-< C-SPC M->")
    (check-equal? before (settled-places))
    (test-browser:press! page "C-g"))
  (page-height! 600))

(test "a click on a picture puts point at it, so v opens it, the one clicked of two side by side"
  (evaluate "window.__opened = []; window.open = (url) => { window.__opened.push(url); return {}; }; true")
  (open! "side-by-side")
  (wait-loaded!)
  (for-each
    (lambda (n x)
      (let ([count (evaluate "window.__opened.length")] [box (evaluate (format "(() => { const r = document.querySelectorAll('.mail-message-body img')[~a].getBoundingClientRect(); return [r.x + r.width * ~a, r.y + r.height / 2]; })()" n x))])
        (test-browser:call
          (lambda ()
            (for-each
              (lambda (type)
                (cdp-call (page-session page) "Input.dispatchMouseEvent"
                  (list (cons "type" type) (cons "x" (vector-ref box 0)) (cons "y" (vector-ref box 1)) '("button" . "left") '("clickCount" . 1))))
              '("mousePressed" "mouseReleased"))))
        (settle!)
        (test-browser:press! page "v")
        (test-runner:wait-until (lambda () (= (+ count 1) (evaluate "window.__opened.length"))))
        (check-equal? (list n x (format "p~a.png" n))
          (list n x (evaluate "fetch(window.__opened.at(-1)).then((r) => r.headers.get('content-disposition').split(`''`)[1])")))))
    '(0 0 1 1) '(0.2 0.8 0.2 0.8)))

(test "in a page 390 px wide no picture is wider than it, and each keeps its proportions"
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride"
        '(("width" . 390) ("height" . 700) ("deviceScaleFactor" . 1) ("mobile" . #f)))))
  (open! "stretched-sent")
  (wait-loaded!)
  (check (evaluate "(() => { const r = document.querySelector('.mail-message-body img').getBoundingClientRect(); return r.right <= 390 && Math.abs(r.width / r.height - 30) < 2; })()"))
  (open! "photo-1@corpus.example")
  (check-equal? 390 (evaluate "document.documentElement.scrollWidth"))
  (check (evaluate "[...document.querySelectorAll('.mail-message-body img')].every((i) => { const r = i.getBoundingClientRect(); return r.right <= 390 && Math.abs(r.width / r.height - 4 / 3) < 0.02; })")))
