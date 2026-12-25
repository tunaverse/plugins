#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (design-tokens) (options) (web) (buffers) (document) (views) (layout) (editing) (status-line) (status-bar) (mail) (mail store) (mail sync) (mail list) (mail view)
        (mail-test maildir) (mail-test corpus) (mail-test marked) (mail-test pictures) (mail-test screens) (views-test settled))

(mail-test/maildir:require-programs! '("notmuch" "python3"))
(mail-test/corpus:make!)
(options:set! mail/sync:command #f)
(options:set! mail/view:form 'original)
(mail-test/pictures:start!)

(define now (time-second (current-time)))

(define (add! id . html)
  (mail-test/maildir:add-message! "work/Lists"
    (mail-test/pictures:bytes "From: Ann <ann@example.net>\nTo: robin@work.example\nSubject: " id "\nMessage-ID: <" id ">\nDate: "
      (mail-test/screens:date-at (- now 3600)) "\nMIME-Version: 1.0\nContent-Type: text/html; charset=utf-8\n\n" (apply string-append "<!doctype html>" html))
    "S"))

(define (at path) (mail-test/pictures:address path))
(define (repeat n proc) (apply string-append (map proc (iota n))))

(define filler (repeat 30 (lambda (i) (format "<p>paragraph ~a of the letter</p>" i))))

(add! "letter"
  "<style>body{margin:0;font-family:Arial} .side{width:140px;background:#eee} td{padding:4px;vertical-align:top} .btn{background:#123;color:#fff;padding:9px;display:inline-block}"
  "@media (max-width:480px){.wide{display:none}} @media (min-width:481px){.narrow{display:none}}</style>"
  "<table width=100%><tr><td class=side>left words here<td><h1>Alpha heading</h1><p>beta gamma <b>delta</b> epsilon</p><table><tr><td>inner one<td>inner two</table>"
  "<p class=wide>wide words</p><p class=narrow>narrow words</p><a class=btn href='https://shop.example/'>Go shopping</a></table><hr style='outline:none!important'>" filler)

(define names '("*" ":root" "html" "body" "div" "span" "section" ".view" ".line" ".view-lines" ".node" ".status-line" ".status-bar" ".status-bar-start" ".echo-area" ".mail-thread" ".mail-original" "main" "#screen" "[data-tuna-at]" "tuna-scroller" ".at-cursor"))
(define pink "{background:#f0f!important;color:#0f0!important;outline:9px solid red!important;font-size:30px!important;display:inline!important;opacity:.5!important}")

(add! "hostile"
  "<html onload=\"window.__ran='html'\"><head><base href='" (at "/base/") "'><meta http-equiv=refresh content='0;url=" (at "/refresh") "'><link rel=stylesheet href='" (at "/link.css") "'><style>"
  (repeat (length names) (lambda (i) (string-append (list-ref names i) pink)))
  "}}}*" pink "@layer preferences,themes,defaults;@layer preferences{*" pink "}@scope(:root){*" pink "}</sty\\le>::view-transition-old(root){display:none}::highlight(views-region){color:red}"
  "@import '" (at "/import.css") "';@font-face{font-family:Arial;src:url(" (at "/font.woff") ")}@property --tuna-surface{syntax:'*';inherits:true;initial-value:red}"
  ".cover{position:fixed!important;inset:0;top:-900px;left:-900px;width:5000px;height:5000px;z-index:2147483647!important;background:#ff0!important}"
  ".stick{position:sticky!important;top:0;bottom:0;z-index:2147483647!important;background:#0ff!important} .out{margin:-900px;transform:translate(-50px,900px)!important;background:#0ff}"
  "p{background:url(" (at "/style.png") ")} i{background:u\\72l(" (at "/escaped.png") ")} u{background-image:image-set('" (at "/set.png") "' 1x)} b::before{content:url(" (at "/before.png") ")} em{--x:url(" (at "/variable.png") ");background:var(--x)}"
  "</style></head><body onload=\"window.__ran='body'\" background='" (at "/body.png") "' class=view id=screen data-init=\"fetch('" (at "/init") "')\" data-on:click=\"window.__ran='data'\">"
  "<div class=cover>over</div><div class=stick>stuck</div><div class=out>out</div><p style=\"background-image:url('" (at "/inline.png") "')\">hostile words</p><i>i</i><u>u</u><b>b</b><em>e</em>"
  "<table background='" (at "/table.png") "'><tr><td>cell</table><img src='" (at "/shown-20x20.png") "' alt=pic onerror=\"window.__ran='img'\"><img src='" (at "/pixel-1x1.png") "' width=1 height=1>"
  "<script>window.__ran='script'</script><svg onload=\"window.__ran='svg'\"><image href='" (at "/svg.png") "'/></svg><iframe src='" (at "/frame") "'></iframe><form action='" (at "/form") "'><input autofocus onfocus=\"window.__ran='focus'\"></form>"
  "<a href=\"javascript:window.__ran='link'\">run</a>")

(add! "backgrounds"
  "<style>p{background:url(" (at "/style.png") ")} i{display:block;background:u\\72l(" (at "/escaped.png") ")} b{display:block;background-image:image-set('" (at "/set.png") "' 1x)}"
  " .tiny{width:1px;background:url(" (at "/tiny.png") ")} em{--x:url(" (at "/variable.png") ");background:var(--x)}</style>"
  "<body background='" (at "/body.png") "'><p>first words</p><i>i</i><b>b</b><em>e</em><p class=tiny>t</p><p style=\"background-image:url('" (at "/inline.png") "')\">inline</p>"
  "<table background='" (at "/table.png") "'><tr><td>cell</table><img src='" (at "/shown-20x20.png") "' alt=pic><img src='" (at "/pixel-1x1.png") "' width=1 height=1>")

(add! "wide" "<table width=900><tr><td>near words<td align=right>far words</table>" filler)
(for-each
  (lambda (name)
    (add! (string-append "climbs-" name) (repeat 14 (lambda (i) (format "<ul><li>a<~a><li>b</~a></ul>" name name)))
      "<div class=cover style='position:absolute;inset:0;width:9000px;height:9000px;background:#ff0;z-index:9'>over</div>"))
  '("menu" "fieldset"))
(add! "scrolls" "<p>above</p><div style='overflow:auto;height:80px'>" (repeat 40 (lambda (i) (format "<p>inside ~a.</p>" i))) "</div><p>below</p>")
(add! "pointed" "<style>p{background:url(" (at "/rest.png") ")} p:hover{color:red;background:url(" (at "/hover.png") ")} p:hover::before{content:'';background:url(" (at "/before-hover.png") ")}</style><p>over here</p>")
(add! "harmless" "<p>harmless words</p>")
(mail-test/maildir:notmuch "new")

(define page (test-browser:open (page-options [width 1000] [height 700] [color-scheme (color-scheme light)])))
(define (evaluate js) (views-test/settled:evaluate page js))
(evaluate views-test/settled:install-js)
(define (view) (layout:selected-view))
(define (settle!) (views-test/settled:settle! page (views:id (view))))
(define (text) (mail-test/screens:text-of (mail-test/screens:shown)))
(define (shows? part) (mail-test/maildir:contains? (text) part))

(define all (mail/list:show! "everything" "*" #t))

(define (open! id)
  (mail/view:show! (car (mail/store:search (format "id:~a" id) 1 #t)) all (lambda (b) (layout:switch-to-buffer b) (view)))
  (settle!))

(define (requests-so-far)
  (let ([mark (format "/mark~a" (length (mail-test/pictures:requests)))])
    (evaluate (format "fetch(~s, { mode: 'no-cors' }).then(() => true)" (at mark)))
    (test-runner:wait-until (lambda () (member mark (mail-test/pictures:paths))))
    (remp (lambda (path) (mail-test/maildir:contains? path "/mark")) (mail-test/pictures:paths))))

(define (goto! part) (views:set-point! (view) (mail-test/screens:position-of (mail-test/screens:shown) part)) (settle!))

(define (places)
  (evaluate
    (string-append "(() => { const o = document.querySelector('.mail-original').getBoundingClientRect(); return [...document.querySelectorAll('.mail-original :is(td, h1, mailp, a, b, .line)')]"
      ".map((e) => { const r = e.getBoundingClientRect(); return [r.left - o.left, r.top - o.top, r.width, r.height].map(Math.round).join(' '); }); })()")))

(define (ground) (evaluate "getComputedStyle(document.querySelector('.mail-original-page')).backgroundColor + getComputedStyle(document.querySelector('.mail-original h1')).color"))

(define (scheme! value)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setEmulatedMedia"
        (list (cons "features" (vector (list '("name" . "prefers-color-scheme") (cons "value" value)))))))))

(test "the message stands on a page of its own, white in light and in dark, its columns side by side as its sender laid them, and has the sender's colours"
  (open! "letter")
  (check-equal? '#(#t "rgb(17, 34, 51)" "rgb(255, 255, 255)" "Arial" "0px")
    (evaluate
      (string-append "(() => { const [a, b] = [...document.querySelectorAll('.mail-original td')].map((e) => e.getBoundingClientRect()); const go = getComputedStyle(document.querySelector('.mail-original a'));"
        " const td = getComputedStyle(document.querySelector('.mail-original td')); return [a.top === b.top && a.right <= b.left && Math.round(a.width) === 148, go.backgroundColor, go.color, td.fontFamily, td.borderTopWidth]; })()")))
  (let ([light (ground)])
    (check-equal? "rgb(255, 255, 255)rgb(0, 0, 0)" light)
    (scheme! "dark")
    (check-equal? light (ground))
    (scheme! "light")))

(define edge
  (string-append "(() => { const page = document.querySelector('.mail-original-page'), s = getComputedStyle(page), probe = document.body.appendChild(document.createElement('i')); probe.style.color = 'var(--tuna-border)';"
    " const color = getComputedStyle(probe).color; probe.remove(); return [...['Top', 'Right', 'Bottom', 'Left'].map((side) => s['border' + side + 'Width'] + s['border' + side + 'Style'] + (s['border' + side + 'Color'] === color)),"
    " s.backgroundColor, s.overflow, document.querySelector('.mail-original').scrollWidth <= document.querySelector('.mail-original').clientWidth]; })()"))

(test "Tuna's own border stands round the sender's page in light and in dark, past which nothing of the page is drawn, and widens nothing"
  (let ([bordered '#("1pxsolidtrue" "1pxsolidtrue" "1pxsolidtrue" "1pxsolidtrue" "rgb(255, 255, 255)" "clip" #t)])
    (check-equal? bordered (evaluate edge))
    (scheme! "dark")
    (check-equal? bordered (evaluate edge))
    (scheme! "light")
    (open! "hostile")
    (check-equal? "1pxsolidtrue" (vector-ref (evaluate edge) 0))
    (open! "letter")))

(test "a search, M-s l, a jump and the region mark the design's words and move none of its columns, and a jump labels what it matches"
  (goto! "left words")
  (let ([rest (places)])
    (check (> (vector-length rest) 40))
    (check-equal? (cons rest 2)
      (mail-test/marked:during-jump! page "i n n e r" "inner" 2 (lambda () (cons (places) (evaluate "document.querySelectorAll('.mail-original [data-flash-label]').length")))))
    (settle!)
    (check-equal? rest (mail-test/marked:during-line-picker! page "i n n e r" places))
    (settle!)
    (test-browser:press! page "C-s i n n e r")
    (settle!)
    (check-equal? (list rest '#("inner")) (list (places) (evaluate "[...document.querySelectorAll('.mail-original [data-face=\"match\"]')].map((e) => e.textContent)")))
    (test-browser:press! page "C-g C-g")
    (settle!)
    (test-browser:press! page "C-SPC C-n C-n C-n")
    (settle!)
    (check-equal? rest (places))
    (check (evaluate "[...CSS.highlights.get('views-region')].length > 0"))
    (test-browser:press! page "C-g")))

(define (click! js)
  (let ([spot (evaluate js)])
    (test-browser:call
      (lambda ()
        (for-each
          (lambda (type)
            (cdp-call (page-session page) "Input.dispatchMouseEvent"
              (list (cons "type" type) (cons "x" (vector-ref spot 0)) (cons "y" (vector-ref spot 1)) '("button" . "left") '("clickCount" . 1))))
          '("mousePressed" "mouseReleased"))))
    (settle!)))

(test "a click on a letter in a cell puts point at it, and moves by rows go from there down the design's own rows"
  (click! (string-append "(() => { const line = [...document.querySelectorAll('.mail-original .line')].find((l) => l.textContent === 'inner two'); const r = document.createRange(); const t = document.createTreeWalker(line, 4).nextNode();"
            " r.setStart(t, 6); r.setEnd(t, 7); const b = r.getBoundingClientRect(); return [b.left + b.width / 4, b.top + b.height / 2]; })()"))
  (check-equal? (+ 6 (mail-test/screens:position-of (mail-test/screens:shown) "inner two")) (views:point (view)))
  (test-browser:press! page "C-n")
  (check-equal? "wide words" (mail-test/screens:line-at-point)))

(test "the cursor shows on a line drawn across, whatever outline the sender gives it"
  (views:set-point! (view)
    (let* ([doc (buffers:document (mail-test/screens:shown))])
      (let loop ([p (mail-test/screens:position-of (mail-test/screens:shown) "Go shopping")])
        (let ([t (document:token doc p)]) (if (and (document:node? t) (document:atom? t)) p (loop (+ p 1)))))))
  (settle!)
  (check-equal? '#(1 "solid") (evaluate "(() => { const all = document.querySelectorAll('.mail-original hr.at-cursor'); return [all.length, all.length === 1 && getComputedStyle(all[0]).outlineStyle]; })()")))

(define (resize! width)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride" (list (cons "width" width) '("height" . 700) '("deviceScaleFactor" . 1) '("mobile" . #f))))))

(test "a window made narrow shows what the sender shows at that width and holds none of what it hides, with no key pressed, and so when it is made wide"
  (check-equal? '(#t #f) (map shows? '("wide words" "narrow words")))
  (resize! 480)
  (test-runner:wait-until (lambda () (shows? "narrow words")))
  (check-equal? #f (shows? "wide words"))
  (settle!)
  (check-equal? 480 (evaluate "document.documentElement.scrollWidth"))
  (resize! 1000)
  (test-runner:wait-until (lambda () (shows? "wide words")))
  (check-equal? #f (shows? "narrow words"))
  (settle!))

(define (shown? words)
  (evaluate
    (format
      (string-append "(() => { const line = [...document.querySelectorAll('.mail-original .line')].find((l) => l.textContent === ~s); const range = document.createRange(); range.selectNodeContents(line);"
        " const r = range.getBoundingClientRect(), v = line.closest('.view').getBoundingClientRect(), p = line.closest('.mail-original-page').getBoundingClientRect();"
        " return r.left >= v.left && r.right <= v.right && r.right <= p.right && line.contains(document.elementFromPoint(r.left + r.width / 2, r.top + r.height / 2)); })()")
      words)))

(test "a design wider than the window is on its white page to its far side, and the view goes sideways to point there and back"
  (resize! 500)
  (open! "wide")
  (test-browser:press! page "C-s f a r SPC w o r d s RET")
  (settle!)
  (check-equal? '(#f #t) (map shown? '("near words" "far words")))
  (goto! "near words")
  (check-equal? '(#t #f) (map shown? '("near words" "far words")))
  (resize! 1000)
  (settle!))

(define outside
  (string-append "[...document.querySelectorAll('body, body *')].filter((e) => !e.closest('.mail-thread, .status-line > *, .status-bar > *')).map((e) => { const s = getComputedStyle(e);"
    " return [e.tagName, ...['color', 'backgroundColor', 'outline', 'fontSize', 'fontFamily', 'display', 'opacity', 'position', 'transform', 'margin', 'zIndex', 'width'].map((k) => s[k])].join('|'); })"))

(define (under selector)
  (evaluate (format "(() => { const r = document.querySelector(~s).getBoundingClientRect(); return document.elementFromPoint(r.left + r.width / 2, r.top + r.height / 2).closest(~s) !== null; })()" selector selector)))

(test "a hostile design changes nothing outside its own page, covers nothing, runs nothing and asks no server for anything"
  (open! "harmless")
  (let ([before (evaluate outside)])
    (open! "hostile")
    (check (evaluate "document.querySelector('.mail-original') !== null"))
    (check-equal? before (evaluate outside))
    (check-equal? '(#t #t #t #t) (map under '(".status-line" ".status-bar" ".mail-thread-subject" ".mail-message-from")))
    (check-equal? #t
      (evaluate "(() => { const o = document.querySelector('.mail-original').getBoundingClientRect(); const e = document.elementFromPoint(o.left + 5, o.top - 3); return e === null || e.closest('.mail-original') === null; })()"))
    (check-equal? #t (evaluate "window.__ran === undefined"))
    (check-equal? '() (requests-so-far))
    (check-equal? '#()
      (evaluate "[...document.querySelectorAll('.mail-original *')].flatMap((e) => e.getAttributeNames()).filter((n) => /^on|^data-(init|on:click)|^name$/.test(n))"))))

(test "a design whose lists a browser would end early stays in its page, all of it, and covers nothing"
  (for-each
    (lambda (id)
      (open! id)
      (check-equal? '#(#t 1) (evaluate "(() => { const over = [...document.querySelectorAll('.line')].filter((l) => l.textContent === 'over'); return [over.every((l) => l.closest('.mail-original-page > mailhtml > mailbody') !== null), over.length]; })()"))
      (check-equal? '(#t #t #t) (map under '(".status-line" ".status-bar" ".mail-thread-subject"))))
    '("climbs-menu" "climbs-fieldset")))

(test "point in a box its sender lets scroll is in sight"
  (open! "scrolls")
  (goto! "inside 30.")
  (check (evaluate
           (string-append "(() => { const line = [...document.querySelectorAll('.mail-original .line')].find((l) => l.textContent === 'inside 30.'); const r = document.createRange(); r.selectNodeContents(line);"
             " const b = r.getBoundingClientRect(); return line.contains(document.elementFromPoint(b.left + 5, b.top + b.height / 2)); })()"))))

(define fetched '("/body.png" "/escaped.png" "/inline.png" "/shown-20x20.png" "/style.png" "/table.png"))

(test "until Load a design asks for none of its pictures, and then for them alone, those its styles name too, by requests that do not name Tuna"
  (open! "backgrounds")
  (check (shows? "6 pictures on the network not loaded. Load"))
  (check-equal? '() (requests-so-far))
  (goto! "first words")
  (test-browser:press! page "i")
  (test-runner:wait-until (lambda () (for-all (lambda (path) (member path (mail-test/pictures:paths))) fetched)) mail-test/pictures:paths)
  (settle!)
  (check-equal? fetched (list-sort string<? (requests-so-far)))
  (let ([tuna (let ([url (web:url)]) (substring url 7 (- (string-length url) 1)))])
    (for-each
      (lambda (line)
        (unless (mail-test/maildir:contains? line "/mark")
          (check-equal? (list line #f #f #f #f) (cons line (map (lambda (part) (mail-test/maildir:contains? line part)) (list tuna "referer=" "origin=" "cookie="))))))
      (mail-test/pictures:requests))))

(test "the pointer over a design asks no server for anything"
  (test-browser:press! page "h")
  (open! "pointed")
  (goto! "over here")
  (test-browser:press! page "i")
  (test-runner:wait-until (lambda () (member "/rest.png" (mail-test/pictures:paths))) mail-test/pictures:paths)
  (settle!)
  (let ([before (requests-so-far)] [spot (evaluate "(() => { const b = document.querySelector('.mail-original mailp').getBoundingClientRect(); return [b.left + 9, b.top + b.height / 2]; })()")])
    (test-browser:call (lambda () (cdp-call (page-session page) "Input.dispatchMouseEvent" (list '("type" . "mouseMoved") (cons "x" (vector-ref spot 0)) (cons "y" (vector-ref spot 1))))))
    (settle!)
    (check-equal? '#(#t "rgb(255, 0, 0)") (evaluate "(() => { const p = document.querySelector('.mail-original mailp'); return [p.matches(':hover'), getComputedStyle(p).color]; })()"))
    (check-equal? before (requests-so-far)))
  (open! "backgrounds"))

(test "letters typed in the design are the thread's keys"
  (test-browser:press! page "h")
  (test-runner:wait-until (lambda () (evaluate "document.querySelector('.mail-original') === null")))
  (test-browser:press! page "q")
  (test-runner:wait-until (lambda () (not (mail-test/maildir:contains? (or (mail-test/screens:shown-name) "") "backgrounds")))))
